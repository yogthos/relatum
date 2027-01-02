(ns relatum.csv
  "CSV in and out of relatum tables.

  The format is RFC 4180: fields separated by commas (or :separator), a field
  holding the separator, a quote or a line break is quoted, and a quote inside
  one is doubled. Lines end in LF or CRLF.

  Text has no types, so a cell is read by its column's declared type
  (relatum.type/read-value): \"42\" goes into an :int column as 42, \"true\"
  into a :bool as true. An unquoted empty cell is a missing value, so a
  column's default applies; a quoted empty cell \"\" is the empty string.
  Rows are validated and inserted like any other, in one transaction, and
  computed columns are derived rather than read - a table exported with them
  loads back.

    (require '[relatum.csv :as csv])

    (-> (rc/create-db)
        (csv/insert :person \"id,name,balance\\n1,Ada,100\\n\")
        (csv/export :person))
    ;; => \"id,name,balance\\n1,Ada,100.0\\n\""
  (:require [clojure.string :as str]
            [jolt.native :refer [native defnative]]
            [relatum.core :as rc]
            [relatum.plan :as plan]
            [relatum.schema :as s]
            [relatum.type :as type]))

;; ---------------------------------------------------------------------------
;; the format

(defn- unterminated [line]
  (ex-info (str "Unterminated quoted field starting on line " line)
           {:relatum/error :csv-unterminated-quote :line line}))

;; ── Native ^bytes CSV structural scanner & typed numeric parsers ──────
;; States: 0 = :start, 1 = :unquoted, 2 = :quoted, 3 = :after-quote
;; Flags:  bit 0 (1) = quoted, bit 1 (2) = has doubled "" escape,
;;         bit 2 (4) = trailing chars after close quote (rare fallback)

(defn- csv-scan-count-native!
  "Pass 1 over UTF-8 CSV bytes: count non-blank rows and total fields into
   `meta` [n-rows n-fields err-line]. err-line > 0 signals unterminated quote."
  [^bytes buf ^long n ^long sep ^longs meta]
  (native [^bytes buf ^long n ^long sep ^longs meta]
    (loop [i 0 state 0 rf 0 nrows 0 nfields 0 line 1 qline 1]
      (if (>= i n)
        (cond
          (= state 2)
          (do
            (aset meta 0 0)
            (aset meta 1 0)
            (aset meta 2 qline))

          (and (= state 0) (zero? rf))
          (do
            (aset meta 0 nrows)
            (aset meta 1 nfields)
            (aset meta 2 0))

          :else
          (do
            (aset meta 0 (inc nrows))
            (aset meta 1 (+ nfields (inc rf)))
            (aset meta 2 0)))
        (let [c (aget buf i)]
          (if (= state 2)
            ;; :quoted
            (if (= c 34)
              (recur (inc i) 3 rf nrows nfields line qline)
              (recur (inc i) 2 rf nrows nfields (if (= c 10) (inc line) line) qline))
            ;; :start (0), :unquoted (1), :after-quote (3)
            (cond
              (and (= c 34) (= state 3))
              (recur (inc i) 2 rf nrows nfields line qline)

              (and (= c 34) (= state 0))
              (recur (inc i) 2 rf nrows nfields line line)

              (= c sep)
              (recur (inc i) 0 (inc rf) nrows nfields line qline)

              (or (= c 10) (= c 13))
              (let [crlf (and (= c 13) (< (inc i) n) (= 10 (aget buf (inc i))))
                    next-i (if crlf (+ i 2) (inc i))]
                (if (and (= state 0) (zero? rf))
                  (recur next-i 0 0 nrows nfields (inc line) qline)
                  (recur next-i 0 0 (inc nrows) (+ nfields (inc rf)) (inc line) qline)))

              :else
              (recur (inc i) 1 rf nrows nfields line qline))))))))

(defn- csv-scan-fill-native!
  "Pass 2 over UTF-8 CSV bytes: record row offsets, 1-based row start lines,
   and per-field [f-start, f-end, f-flags] byte ranges."
  [^bytes buf ^long n ^long sep
   ^longs row-off ^longs row-line ^longs f-start ^longs f-end ^longs f-flags]
  (native [^bytes buf ^long n ^long sep
           ^longs row-off ^longs row-line ^longs f-start ^longs f-end ^longs f-flags]
    (loop [i 0 state 0 flags 0 fs 0 fe 0 rf 0 ri 0 fi 0 line 1 rline 1]
      (if (>= i n)
        (if (and (= state 0) (zero? rf))
          (aset row-off ri fi)
          (do
            (aset f-start fi fs)
            (aset f-end fi (if (= state 0) fs fe))
            (aset f-flags fi flags)
            (aset row-off ri (- fi rf))
            (aset row-line ri rline)
            (aset row-off (inc ri) (inc fi))))
        (let [c (aget buf i)]
          (if (= state 2)
            ;; :quoted
            (if (= c 34)
              (recur (inc i) 3 flags fs i rf ri fi line rline)
              (recur (inc i) 2 flags fs fe rf ri fi (if (= c 10) (inc line) line) rline))
            ;; :start (0), :unquoted (1), :after-quote (3)
            (cond
              (and (= c 34) (= state 3))
              (recur (inc i) 2 (bit-or flags 2) fs fe rf ri fi line rline)

              (and (= c 34) (= state 0))
              (recur (inc i) 2 1 (inc i) (inc i) rf ri fi line rline)

              (= c sep)
              (do
                (aset f-start fi fs)
                (aset f-end fi (if (= state 0) fs fe))
                (aset f-flags fi flags)
                (recur (inc i) 0 0 (inc i) (inc i) (inc rf) ri (inc fi) line rline))

              (or (= c 10) (= c 13))
              (let [crlf (and (= c 13) (< (inc i) n) (= 10 (aget buf (inc i))))
                    next-i (if crlf (+ i 2) (inc i))
                    next-line (inc line)]
                (if (and (= state 0) (zero? rf))
                  (recur next-i 0 0 next-i next-i 0 ri fi next-line next-line)
                  (do
                    (aset f-start fi fs)
                    (aset f-end fi (if (= state 0) fs fe))
                    (aset f-flags fi flags)
                    (aset row-off ri (- fi rf))
                    (aset row-line ri rline)
                    (recur next-i 0 0 next-i next-i 0 (inc ri) (inc fi) next-line next-line))))

              :else
              (if (= state 0)
                (recur (inc i) 1 0 i (inc i) rf ri fi line rline)
                (if (= state 3)
                  ;; Unusual trailing content after closing quote: mark slow fallback (bit 2)
                  (recur (inc i) 1 (bit-or flags 4) (dec fs) (inc i) rf ri fi line rline)
                  (recur (inc i) 1 flags fs (inc i) rf ri fi line rline))))))))))

(defn- csv-check-width-native
  "Return the first row index (starting at `start-row`) whose field count
   differs from `expected`, or -1 if every row matches."
  [^longs row-off ^long start-row ^long n-rows ^long expected]
  (native [^longs row-off ^long start-row ^long n-rows ^long expected]
    (loop [r start-row]
      (if (< r n-rows)
        (if (not= (- (aget row-off (inc r)) (aget row-off r)) expected)
          r
          (recur (inc r)))
        -1))))

(defn- csv-parse-int-col-native!
  "Parse an :int column directly from UTF-8 bytes into `out-vals` and `out-status`
   (0 = blank/nil, 1 = parsed ok, 2 = fallback to Clojure read-value).
   Fast path handles trimmed signed integers up to 17 significant digits
   (guaranteed within Chez fixnum range, zero overflow)."
  [^bytes buf ^longs row-off ^longs f-start ^longs f-end ^longs f-flags
   ^long start-row ^long n-rows ^long col-idx ^longs out-vals ^longs out-status]
  (native [^bytes buf ^longs row-off ^longs f-start ^longs f-end ^longs f-flags
           ^long start-row ^long n-rows ^long col-idx ^longs out-vals ^longs out-status]
    (loop [r start-row oi 0]
      (when (< r n-rows)
        (let [fi (+ (aget row-off r) col-idx)
              fl (aget f-flags fi)]
          (if (not (zero? (bit-and fl 6)))
            (aset out-status oi 2)
            (let [s0 (aget f-start fi)
                  e0 (aget f-end fi)
                  ;; Trim ASCII Character/isWhitespace (9..13, 28..31, 32)
                  s (loop [p s0]
                      (if (< p e0)
                        (let [b (aget buf p)]
                          (if (or (= b 32) (and (>= b 9) (<= b 13)) (and (>= b 28) (<= b 31)))
                            (recur (inc p))
                            p))
                        p))
                  e (loop [p e0]
                      (if (> p s)
                        (let [b (aget buf (dec p))]
                          (if (or (= b 32) (and (>= b 9) (<= b 13)) (and (>= b 28) (<= b 31)))
                            (recur (dec p))
                            p))
                        p))]
              (if (= s e)
                (aset out-status oi 0)
                (let [c0 (aget buf s)
                      neg (= c0 45)
                      pos (= c0 43)
                      p0 (if (or neg pos) (inc s) s)]
                  (if (= p0 e)
                    (aset out-status oi 2)
                    ;; Skip leading zeros
                    (let [p1 (loop [p p0]
                               (if (and (< p e) (= (aget buf p) 48))
                                 (recur (inc p))
                                 p))
                          sig-len (- e p1)]
                      (if (> sig-len 17)
                        (aset out-status oi 2)
                        (loop [p p1 acc 0 ok true]
                          (if (and (< p e) ok)
                            (let [b (aget buf p)]
                              (if (and (>= b 48) (<= b 57))
                                (recur (inc p) (+ (* acc 10) (- b 48)) true)
                                (recur p acc false)))
                            (if ok
                              (do
                                (aset out-vals oi (if neg (- acc) acc))
                                (aset out-status oi 1))
                              (aset out-status oi 2))))))))))))
        (recur (inc r) (inc oi))))))

(defn- csv-parse-real-col-native!
  "Parse a :real column directly from UTF-8 bytes into `out-vals` and `out-status`
   (0 = blank/nil, 1 = parsed ok, 2 = fallback to Clojure read-value).
   Uses Clinger's exact binary64 fast path: <= 15 significant digits and
   <= 15 fractional digits, where both significand and 10^k are exact doubles."
  [^bytes buf ^longs row-off ^longs f-start ^longs f-end ^longs f-flags
   ^long start-row ^long n-rows ^long col-idx ^doubles out-vals ^longs out-status]
  (native [^bytes buf ^longs row-off ^longs f-start ^longs f-end ^longs f-flags
           ^long start-row ^long n-rows ^long col-idx ^doubles out-vals ^longs out-status]
    (let [pow10 (double-array 16)]
      (aset pow10 0 1.0)
      (loop [k 1 p 10.0]
        (when (< k 16)
          (aset pow10 k p)
          (recur (inc k) (* p 10.0))))
      (loop [r start-row oi 0]
        (when (< r n-rows)
          (let [fi (+ (aget row-off r) col-idx)
                fl (aget f-flags fi)]
            (if (not (zero? (bit-and fl 6)))
              (aset out-status oi 2)
              (let [s0 (aget f-start fi)
                    e0 (aget f-end fi)
                    s (loop [p s0]
                        (if (< p e0)
                          (let [b (aget buf p)]
                            (if (or (= b 32) (and (>= b 9) (<= b 13)) (and (>= b 28) (<= b 31)))
                              (recur (inc p))
                              p))
                          p))
                    e (loop [p e0]
                        (if (> p s)
                          (let [b (aget buf (dec p))]
                            (if (or (= b 32) (and (>= b 9) (<= b 13)) (and (>= b 28) (<= b 31)))
                              (recur (dec p))
                              p))
                          p))]
                (if (= s e)
                  (aset out-status oi 0)
                  (let [c0 (aget buf s)
                        neg (= c0 45)
                        pos (= c0 43)
                        p0 (if (or neg pos) (inc s) s)]
                    (if (= p0 e)
                      (aset out-status oi 2)
                      (loop [p p0 acc 0 sig 0 frac 0 seen-dot false has-digit false ok true]
                        (if (and (< p e) ok)
                          (let [b (aget buf p)]
                            (cond
                              (and (>= b 48) (<= b 57))
                              (let [d (- b 48)
                                    nsig (if (and (zero? sig) (zero? d)) 0 (inc sig))
                                    nfrac (if seen-dot (inc frac) frac)]
                                (if (or (> nsig 15) (> nfrac 15))
                                  (recur p acc sig frac seen-dot has-digit false)
                                  (recur (inc p) (+ (* acc 10) d) nsig nfrac seen-dot true true)))

                              (and (= b 46) (not seen-dot))
                              (recur (inc p) acc sig frac true has-digit true)

                              :else
                              (recur p acc sig frac seen-dot has-digit false)))
                          (if (and ok has-digit)
                            (let [v (/ (double acc) (aget pow10 frac))]
                              (aset out-vals oi (if neg (- v) v))
                              (aset out-status oi 1))
                            (aset out-status oi 2))))))))))
          (recur (inc r) (inc oi)))))))

(defn- csv-parse-bool-col-native!
  "Parse a :bool column directly from UTF-8 bytes into `out-vals` (0=false, 1=true)
   and `out-status` (0=blank/nil, 1=ok, 2=fallback)."
  [^bytes buf ^longs row-off ^longs f-start ^longs f-end ^longs f-flags
   ^long start-row ^long n-rows ^long col-idx ^longs out-vals ^longs out-status]
  (native [^bytes buf ^longs row-off ^longs f-start ^longs f-end ^longs f-flags
           ^long start-row ^long n-rows ^long col-idx ^longs out-vals ^longs out-status]
    (loop [r start-row oi 0]
      (when (< r n-rows)
        (let [fi (+ (aget row-off r) col-idx)
              fl (aget f-flags fi)]
          (if (not (zero? (bit-and fl 6)))
            (aset out-status oi 2)
            (let [s0 (aget f-start fi)
                  e0 (aget f-end fi)
                  s (loop [p s0]
                      (if (< p e0)
                        (let [b (aget buf p)]
                          (if (or (= b 32) (and (>= b 9) (<= b 13)) (and (>= b 28) (<= b 31)))
                            (recur (inc p))
                            p))
                        p))
                  e (loop [p e0]
                      (if (> p s)
                        (let [b (aget buf (dec p))]
                          (if (or (= b 32) (and (>= b 9) (<= b 13)) (and (>= b 28) (<= b 31)))
                            (recur (dec p))
                            p))
                        p))
                  len (- e s)]
              (cond
                (= len 0) (aset out-status oi 0)

                (= len 1)
                (let [b (aget buf s)]
                  (cond
                    (or (= b 49) (= b 116) (= b 84)) (do (aset out-vals oi 1) (aset out-status oi 1))
                    (or (= b 48) (= b 102) (= b 70)) (do (aset out-vals oi 0) (aset out-status oi 1))
                    :else (aset out-status oi 2)))

                (= len 4)
                (let [b0 (bit-or (aget buf s) 32)
                      b1 (bit-or (aget buf (+ s 1)) 32)
                      b2 (bit-or (aget buf (+ s 2)) 32)
                      b3 (bit-or (aget buf (+ s 3)) 32)]
                  (if (and (= b0 116) (= b1 114) (= b2 117) (= b3 101))
                    (do (aset out-vals oi 1) (aset out-status oi 1))
                    (aset out-status oi 2)))

                (= len 5)
                (let [b0 (bit-or (aget buf s) 32)
                      b1 (bit-or (aget buf (+ s 1)) 32)
                      b2 (bit-or (aget buf (+ s 2)) 32)
                      b3 (bit-or (aget buf (+ s 3)) 32)
                      b4 (bit-or (aget buf (+ s 4)) 32)]
                  (if (and (= b0 102) (= b1 97) (= b2 108) (= b3 115) (= b4 101))
                    (do (aset out-vals oi 0) (aset out-status oi 1))
                    (aset out-status oi 2)))

                :else (aset out-status oi 2)))))
        (recur (inc r) (inc oi))))))

;; ── Byte-backed scan + field extraction ───────────────────────────────

(defn- unescape-weird-field
  "Re-parse a single rare field that had trailing characters after a closing quote."
  [^String raw]
  (let [n (count raw)
        sb (StringBuilder.)]
    (loop [i 0 state :start]
      (if (>= i n)
        (str sb)
        (let [c (.charAt raw i)]
          (case state
            :quoted (if (= c \")
                      (recur (inc i) :after-quote)
                      (do (.append sb c) (recur (inc i) :quoted)))
            (cond
              (and (= c \") (= state :after-quote))
              (do (.append sb c) (recur (inc i) :quoted))
              (and (= c \") (= state :start))
              (recur (inc i) :quoted)
              :else
              (do (.append sb c) (recur (inc i) :unquoted)))))))))

(defn- extract-field
  "Materialize field `fi` as a Clojure string (or nil for unquoted empty)."
  [^String text ^bytes buf ^boolean ascii? ^longs f-start ^longs f-end ^longs f-flags ^long fi]
  (let [s (aget f-start fi)
        e (aget f-end fi)
        fl (aget f-flags fi)]
    (if (== s e)
      (when (not (zero? (bit-and fl 1))) "")
      (let [raw (if ascii?
                  (subs text s e)
                  (String. buf (int s) (int (- e s)) "UTF-8"))]
        (cond
          (not (zero? (bit-and fl 4))) (unescape-weird-field raw)
          (not (zero? (bit-and fl 2))) (str/replace raw "\"\"" "\"")
          :else raw)))))

(defn- scan-csv-bytes
  "Run the two-pass native ^bytes scanner. Returns a map with arrays, or nil
   when separator is not an ASCII char (caller falls back to char scanner)."
  [^String text sep]
  (when (and (char? sep) (< (long (int sep)) 128))
    (let [sep-code (long (int sep))
          ^bytes buf (.getBytes text "UTF-8")
          n (long (alength buf))
          ascii? (== n (count text))]
      (if (zero? n)
        {:text text :buf buf :ascii? ascii? :n-rows 0 :n-fields 0
         :row-off (long-array 1) :row-line (long-array 0)
         :f-start (long-array 0) :f-end (long-array 0) :f-flags (long-array 0)}
        (let [meta (long-array 3)]
          (csv-scan-count-native! buf n sep-code meta)
          (let [err-line (aget meta 2)]
            (when (pos? err-line)
              (throw (unterminated err-line)))
            (let [n-rows (aget meta 0)
                  n-fields (aget meta 1)
                  row-off (long-array (unchecked-inc n-rows))
                  row-line (long-array n-rows)
                  f-start (long-array n-fields)
                  f-end (long-array n-fields)
                  f-flags (long-array n-fields)]
              (when (pos? n-rows)
                (csv-scan-fill-native! buf n sep-code row-off row-line f-start f-end f-flags))
              {:text text :buf buf :ascii? ascii?
               :n-rows n-rows :n-fields n-fields
               :row-off row-off :row-line row-line
               :f-start f-start :f-end f-end :f-flags f-flags})))))))

(defn- parse-lines-slow
  "Fallback char-by-char parser for non-ASCII separators."
  [text sep]
  (let [n (count text)
        sb (StringBuilder.)]
    (loop [i 0
           state :start
           quoted? false
           row (transient [])
           rows (transient [])
           line 1
           row-line 1
           quote-line 1]
      (let [field (fn []
                    (let [v (if (and (not quoted?) (zero? (.length sb))) nil (str sb))]
                      (.setLength sb 0)
                      v))
            end-row (fn [row]
                      (let [r (persistent! row)]
                        (if (= [nil] r) rows (conj! rows [row-line r]))))]
        (if (>= i n)
          (cond
            (= state :quoted) (throw (unterminated quote-line))
            (and (= state :start) (zero? (count row))) (persistent! rows)
            :else (persistent! (end-row (conj! row (field)))))
          (let [c (.charAt ^String text i)]
            (case state
              :quoted
              (cond
                (= c \") (recur (inc i) :after-quote true row rows line row-line quote-line)
                :else (do (.append sb c)
                          (recur (inc i) :quoted true row rows
                                 (if (= c \newline) (inc line) line) row-line quote-line)))

              (cond
                (and (= c \") (= state :after-quote))
                (do (.append sb c)
                    (recur (inc i) :quoted true row rows line row-line quote-line))

                (and (= c \") (= state :start))
                (recur (inc i) :quoted true row rows line row-line line)

                (= c sep)
                (let [v (field)]
                  (recur (inc i) :start false (conj! row v) rows line row-line quote-line))

                (or (= c \newline) (= c \return))
                (let [crlf? (and (= c \return) (< (inc i) n) (= \newline (.charAt ^String text (inc i))))
                      next-i (if crlf? (+ i 2) (inc i))
                      rows (if (and (= state :start) (zero? (count row)))
                             rows
                             (end-row (conj! row (field))))]
                  (recur next-i :start false (transient []) rows
                         (inc line) (inc line) quote-line))

                :else
                (do (.append sb c)
                    (recur (inc i) :unquoted quoted? row rows line row-line quote-line))))))))))

(defn- parse-lines
  "Parse text into [line fields] pairs, line being the 1-based line the row
  starts on. A blank line is skipped."
  [text sep]
  (if-some [{:keys [buf ascii? n-rows row-off row-line f-start f-end f-flags]}
            (scan-csv-bytes text sep)]
    (let [^longs row-off row-off
          ^longs row-line row-line
          ^longs f-start f-start
          ^longs f-end f-end
          ^longs f-flags f-flags
          ^bytes buf buf
          ascii? (boolean ascii?)
          n-rows (long n-rows)]
      (loop [r 0 out (transient [])]
        (if (< r n-rows)
          (let [f0 (aget row-off r)
                f1 (aget row-off (unchecked-inc r))
                fields (loop [fi f0 row (transient [])]
                         (if (< fi f1)
                           (recur (unchecked-inc fi)
                                  (conj! row (extract-field text buf ascii? f-start f-end f-flags fi)))
                           (persistent! row)))]
            (recur (unchecked-inc r) (conj! out [(aget row-line r) fields])))
          (persistent! out))))
    (parse-lines-slow text sep)))

(defn parse
  "Parse CSV text into a vector of rows, each a vector of strings. An unquoted
  empty field is nil and a quoted one \"\" is the empty string, so the two
  stay distinguishable. Blank lines are skipped. An unterminated quote throws
  {:relatum/error :csv-unterminated-quote :line n}.

  opts: :separator, a char (default \\,)."
  ([text] (parse text nil))
  ([text {:keys [separator]}]
   (let [separator (or separator \,)]
     (if-some [{:keys [buf ascii? n-rows row-off f-start f-end f-flags]}
               (scan-csv-bytes text separator)]
       (let [^longs row-off row-off
             ^longs f-start f-start
             ^longs f-end f-end
             ^longs f-flags f-flags
             ^bytes buf buf
             ascii? (boolean ascii?)
             n-rows (long n-rows)]
         (loop [r 0 out (transient [])]
           (if (< r n-rows)
             (let [f0 (aget row-off r)
                   f1 (aget row-off (unchecked-inc r))
                   fields (loop [fi f0 row (transient [])]
                            (if (< fi f1)
                              (recur (unchecked-inc fi)
                                     (conj! row (extract-field text buf ascii? f-start f-end f-flags fi)))
                              (persistent! row)))]
               (recur (unchecked-inc r) (conj! out fields)))
             (persistent! out))))
       (mapv second (parse-lines-slow text separator))))))

(defn- cell-text
  "A value as the text read-value takes back: keywords without their colon,
  everything else as str."
  [v]
  (if (keyword? v) (subs (str v) 1) (str v)))

(defn- quote-cell [sep v]
  (if (nil? v)
    ""
    (let [t (cell-text v)]
      (if (or (= "" t)
              (str/includes? t "\"")
              (str/includes? t (str sep))
              (str/includes? t "\n")
              (str/includes? t "\r"))
        (str "\"" (str/replace t "\"" "\"\"") "\"")
        t))))

(defn write
  "Write rows (sequences of values) as CSV text, every line ending in a
  newline. nil is an empty field; the empty string is written quoted, \"\", so
  parse reads each back as it was. Keywords lose their colon, other values are
  written with str.

  opts: :separator, a char (default \\,)."
  ([rows] (write rows nil))
  ([rows {:keys [separator]}]
   (let [separator (or separator \,)
         sb (StringBuilder.)
         sep (str separator)]
     (doseq [row rows]
       (.append sb (str/join sep (map #(quote-cell separator %) row)))
       (.append sb "\n"))
     (str sb))))

;; ---------------------------------------------------------------------------
;; tables

(defn- table! [table-name]
  (or (s/table table-name)
      (throw (ex-info (str "Unknown table " table-name)
                      {:relatum/error :unknown-table :table table-name
                       :known (vec (keys (s/tables)))}))))

(defn- at-line
  "Run f, adding the CSV line to the ex-data of a relatum rejection."
  [line f]
  (try (f)
       (catch clojure.lang.ExceptionInfo e
         (if (contains? (ex-data e) :relatum/error)
           (throw (ex-info (ex-message e) (assoc (ex-data e) :line line) e))
           (throw e)))))

(defn- unreadable! [table-name col line raw]
  (throw (ex-info (str "Column " (:name col) " of " table-name " expects "
                       (:sql (:type col)) ", got " (pr-str raw))
                  {:relatum/error :unreadable
                   :table table-name
                   :column (:name col)
                   :expected (:sql (:type col))
                   :value raw
                   :line line})))

(defn- read-lines-fast
  "Schema-directed typed CSV read over the native byte scan: pre-parses :int,
   :real, and :bool columns natively without allocating per-cell strings, and
   resolves column descriptors once instead of per cell."
  [table-name t text {:keys [buf ascii? n-rows row-off row-line f-start f-end f-flags]} columns]
  (let [^longs row-off row-off
        ^longs row-line row-line
        ^longs f-start f-start
        ^longs f-end f-end
        ^longs f-flags f-flags
        ^bytes buf buf
        ascii? (boolean ascii?)
        n-rows (long n-rows)
        header (if columns
                 (mapv #(if (keyword? %) % (keyword (str %))) columns)
                 (if (pos? n-rows)
                   (let [f0 (aget row-off 0)
                         f1 (aget row-off 1)]
                     (loop [fi f0 h (transient [])]
                       (if (< fi f1)
                         (let [s (extract-field text buf ascii? f-start f-end f-flags fi)]
                           (recur (unchecked-inc fi) (conj! h (keyword (or s "")))))
                         (persistent! h))))
                   []))
        start-row (long (if columns 0 (if (pos? n-rows) 1 0)))
        n-body (- n-rows start-row)
        n-cols (long (count header))]
    (if (<= n-body 0)
      []
      (do
        ;; Check row widths in one native pass
        (let [bad-r (csv-check-width-native row-off start-row n-rows n-cols)]
          (when (>= bad-r 0)
            (let [actual (- (aget row-off (unchecked-inc bad-r)) (aget row-off bad-r))
                  line (aget row-line bad-r)]
              (throw (ex-info (str "Line " line " has " actual " fields, the header has " n-cols)
                              {:relatum/error :csv-width :table table-name :line line
                               :expected n-cols :actual actual})))))
        ;; Validate all header names before allocating arrays or running native parsers
        (let [col-by-name (into {} (map (juxt :name identity)) (:columns t))
              first-body-line (aget row-line start-row)]
          (doseq [nm header]
            (when-not (contains? col-by-name nm)
              (throw (ex-info (str "Unknown column " (pr-str nm) " for " table-name)
                              {:relatum/error :unknown-column :table table-name
                               :column nm :known (plan/column-names t)
                               :line first-body-line}))))
          (let [last-idx (into {} (map-indexed (fn [i nm] [nm i]) header))
                col-specs
                (mapv (fn [idx nm]
                        (let [c (get col-by-name nm)
                              kind (get-in c [:type :kind])
                              shadowed? (not= idx (get last-idx nm))
                              gen? (some? (:generated c))]
                          (cond
                            (or shadowed? gen?)
                            {:skip? true :idx idx :col c :name nm}

                            (= :int kind)
                            (let [vs (long-array n-body)
                                  st (long-array n-body)]
                              (csv-parse-int-col-native! buf row-off f-start f-end f-flags
                                                         start-row n-rows idx vs st)
                              {:kind :int :idx idx :col c :name nm :vals vs :status st})

                            (= :real kind)
                            (let [vs (double-array n-body)
                                  st (long-array n-body)]
                              (csv-parse-real-col-native! buf row-off f-start f-end f-flags
                                                          start-row n-rows idx vs st)
                              {:kind :real :idx idx :col c :name nm :vals vs :status st})

                            (= :bool kind)
                            (let [vs (long-array n-body)
                                  st (long-array n-body)]
                              (csv-parse-bool-col-native! buf row-off f-start f-end f-flags
                                                          start-row n-rows idx vs st)
                              {:kind :bool :idx idx :col c :name nm :vals vs :status st})

                            (= :keyword kind)
                            {:kind :keyword :idx idx :col c :name nm :cache (volatile! {})}

                            :else
                            {:kind kind :idx idx :col c :name nm})))
                      (range n-cols)
                      header)]
            (loop [bi 0 out (transient [])]
              (if (< bi n-body)
                (let [r (+ start-row bi)
                      line (aget row-line r)
                      f0 (aget row-off r)
                      row-map
                      (loop [ci 0 m (transient {})]
                        (if (< ci n-cols)
                          (let [spec (nth col-specs ci)]
                            (if (:skip? spec)
                              (recur (unchecked-inc ci) m)
                              (let [nm (:name spec)
                                    kind (:kind spec)
                                    c (:col spec)]
                                (case kind
                                  :int
                                  (let [^longs st (:status spec)
                                        s (aget st bi)]
                                    (cond
                                      (== s 1) (recur (unchecked-inc ci) (assoc! m nm (aget ^longs (:vals spec) bi)))
                                      (== s 0) (recur (unchecked-inc ci) m)
                                      :else
                                      (let [raw (extract-field text buf ascii? f-start f-end f-flags (+ f0 ci))
                                            rv (type/read-value (:type c) raw)]
                                        (if-not (:ok rv)
                                          (unreadable! table-name c line raw)
                                          (let [v (:value rv)]
                                            (recur (unchecked-inc ci) (if (some? v) (assoc! m nm v) m)))))))

                                  :real
                                  (let [^longs st (:status spec)
                                        s (aget st bi)]
                                    (cond
                                      (== s 1) (recur (unchecked-inc ci) (assoc! m nm (aget ^doubles (:vals spec) bi)))
                                      (== s 0) (recur (unchecked-inc ci) m)
                                      :else
                                      (let [raw (extract-field text buf ascii? f-start f-end f-flags (+ f0 ci))
                                            rv (type/read-value (:type c) raw)]
                                        (if-not (:ok rv)
                                          (unreadable! table-name c line raw)
                                          (let [v (:value rv)]
                                            (recur (unchecked-inc ci) (if (some? v) (assoc! m nm v) m)))))))

                                  :bool
                                  (let [^longs st (:status spec)
                                        s (aget st bi)]
                                    (cond
                                      (== s 1) (recur (unchecked-inc ci) (assoc! m nm (== 1 (aget ^longs (:vals spec) bi))))
                                      (== s 0) (recur (unchecked-inc ci) m)
                                      :else
                                      (let [raw (extract-field text buf ascii? f-start f-end f-flags (+ f0 ci))
                                            rv (type/read-value (:type c) raw)]
                                        (if-not (:ok rv)
                                          (unreadable! table-name c line raw)
                                          (let [v (:value rv)]
                                            (recur (unchecked-inc ci) (if (some? v) (assoc! m nm v) m)))))))

                                  (:text :varchar)
                                  (let [raw (extract-field text buf ascii? f-start f-end f-flags (+ f0 ci))]
                                    (recur (unchecked-inc ci) (if (some? raw) (assoc! m nm raw) m)))

                                  :keyword
                                  (let [raw (extract-field text buf ascii? f-start f-end f-flags (+ f0 ci))]
                                    (if (nil? raw)
                                      (recur (unchecked-inc ci) m)
                                      (let [cache (:cache spec)
                                            cached (get @cache raw ::miss)]
                                        (if (not= cached ::miss)
                                          (recur (unchecked-inc ci) (if (some? cached) (assoc! m nm cached) m))
                                          (let [rv (type/read-value (:type c) raw)]
                                            (if-not (:ok rv)
                                              (unreadable! table-name c line raw)
                                              (let [v (:value rv)]
                                                (vswap! cache assoc raw v)
                                                (recur (unchecked-inc ci) (if (some? v) (assoc! m nm v) m)))))))))

                                  ;; :uuid :date :timestamp etc.
                                  (let [raw (extract-field text buf ascii? f-start f-end f-flags (+ f0 ci))]
                                    (if (nil? raw)
                                      (recur (unchecked-inc ci) m)
                                      (let [rv (type/read-value (:type c) raw)]
                                        (if-not (:ok rv)
                                          (unreadable! table-name c line raw)
                                          (let [v (:value rv)]
                                            (recur (unchecked-inc ci) (if (some? v) (assoc! m nm v) m)))))))))))
                          (persistent! m)))]
                  (recur (unchecked-inc bi) (conj! out [line row-map])))
                (persistent! out)))))))))

(defn- read-lines
  "[line typed-row] pairs for CSV text, each row read by its table's types."
  [table-name text {:keys [columns separator]}]
  (let [separator (or separator \,)
        t (table! table-name)]
    (if-some [scanned (scan-csv-bytes text separator)]
      (read-lines-fast table-name t text scanned columns)
      (let [lines (parse-lines-slow text separator)
            [header body] (if columns
                            [(vec columns) lines]
                            [(mapv #(keyword (or % "")) (second (first lines))) (rest lines)])]
        (mapv (fn [[line fields]]
                (when (not= (count fields) (count header))
                  (throw (ex-info (str "Line " line " has " (count fields) " fields, the header has "
                                       (count header))
                                  {:relatum/error :csv-width :table table-name :line line
                                   :expected (count header) :actual (count fields)})))
                [line (at-line line #(s/read-row table-name (zipmap header fields)))])
              body)))))

(defn read-rows
  "The typed rows CSV text holds for `table-name`, without inserting them,
  each read by relatum.schema/read-row. The first line is the header unless
  :columns names the columns. A rejection carries the :line it came from;
  a row with the wrong number of fields is :csv-width.

  opts: :columns, :separator."
  ([table-name text] (read-rows table-name text nil))
  ([table-name text opts] (mapv second (read-lines table-name text opts))))

(defn- auto-column
  "The single :auto :int primary-key column name of table `t`, or nil."
  [t]
  (when (= 1 (count (:pk t)))
    (let [pk (first (:pk t))
          col (some #(when (= (:name %) pk) %) (:columns t))]
      (when (and (:auto? col) (= :int (get-in col [:type :kind])))
        pk))))

(defn insert
  "Insert the rows of CSV text into `table-name`, in one transaction: a bad
  row leaves the database untouched. Each cell is read by its column's type,
  a blank cell takes the column's default, and computed columns are derived,
  not read. The first line is the header unless :columns names the columns.
  A row that does not read or validate is reported with its :line.

    (csv/insert db :person \"id,name\\n1,Ada\\n\")
    (csv/insert db :person \"1,Ada\\n\" {:columns [:id :name]})

  opts: :columns, :separator."
  ([db table-name text] (insert db table-name text nil))
  ([db table-name text opts]
   (let [t (table! table-name)
         lines (read-lines table-name text opts)
         auto-col (auto-column t)
         rows (if (and auto-col (seq lines))
                (let [start (delay (rc/next-id db table-name))]
                  (loop [xs (seq lines) floor 0 out (transient [])]
                    (if-not xs
                      (persistent! out)
                      (let [[line r] (first xs)
                            r (if (nil? (get r auto-col))
                                (assoc r auto-col (max @start floor))
                                r)
                            coerced (at-line line #(s/coerce-row t r))]
                        (recur (next xs) (max floor (inc (get coerced auto-col))) (conj! out r))))))
                (do
                  ;; validate each row here, not only in insert-many, so a rejection can
                  ;; name the line it came from; insert-many's own check is then a formality
                  (doseq [[line r] lines] (at-line line #(s/coerce-row t r)))
                  (mapv second lines)))]
     (rc/insert-many db table-name rows))))

(defn- column-label [k]
  (if (keyword? k) (subs (str k) 1) (str k)))

(defn export
  "CSV text for a table or a query, header first.

  A table name exports every declared column, computed ones included, in
  declaration order, rows sorted by primary key. A query exports :columns
  (default: the keys of its rows, sorted), in the order :sort gives, if any.

    (csv/export db :person)
    (csv/export db [[:from :person] [:where [> :balance 0]]] {:columns [:id :name]})

  opts: :columns, :sort, :separator."
  ([db table-or-query] (export db table-or-query nil))
  ([db table-or-query {:keys [columns sort] :as opts}]
   (let [[query cols sort]
         (if (keyword? table-or-query)
           (let [t (table! table-or-query)]
             [[[:from table-or-query]]
              (or columns (s/column-names table-or-query))
              (or sort (not-empty (:pk t)))])
           [table-or-query columns sort])
         rows (if sort (rc/q db query {:sort sort}) (rc/q db query))
         cols (or cols (vec (clojure.core/sort (into #{} (mapcat keys) rows))))]
     (write (cons (map column-label cols)
                  (map (fn [r] (map #(get r %) cols)) rows))
            (select-keys opts [:separator])))))
