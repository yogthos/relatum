(ns relatum.columnar
  "Opt-in columnar mirror over Relatum tables with Rayforce-inspired native
  analytical kernels compiled through jolt.native.

  Relatum stores immutable sets of row maps so point updates, branching, and
  incremental views stay simple. For analytical workloads over thousands to
  millions of rows, `(columnize db :table)` builds (and caches by immutable
  table-set identity) a typed columnar snapshot with:

  - Primitive typed columns (`^longs` for :int/:bool, `^doubles` for :real,
    dictionary-encoded `^longs` for :keyword/:text/:varchar, `^objects` fallback)
  - 32-bit-per-word validity bitsets (skipped when a column has no nulls)
  - Per-1024-row chunk zone maps (min/max/sum/count) for O(N/1024) whole-table
    aggregates, chunk skipping in filters, and bound pruning in Top-K
  - Three-tier morsel selection (`rowsel`: SEG_NONE / SEG_ALL / SEG_MIX)
  - AOT `defnative` + `^{:specialize [op]}` kernels (100% `jolt build` safe):
    filtered morsel scan, zone-map-accelerated aggregates, dense direct-index
    & mixed-radix composite group-by, chunk-pruned Top-K, open-addressing hash
    join on :int/:dict keys, HyperLogLog `count-distinct-approx`, and
    stack-64-slot-filtered exact `count-distinct`
  - Optional `(jolt.native/jit?)`-gated `native-fn` fused expression compiler
    for arbitrary compound numeric `:where` trees (shape-cached; falls back
    cleanly in static `jolt build` binaries)."
  (:refer-clojure :exclude [filter group-by])
  (:require [clojure.core :as clj]
            [jolt.native :as jn :refer [native defnative]]
            [relatum.engine.expr :as expr]
            [relatum.schema :as schema]))

(def ^:const CHUNK-SIZE 1024)
(def ^:const SEG-NONE 0)
(def ^:const SEG-ALL 1)
(def ^:const SEG-MIX 2)

;; Opcode table shared with ^{:specialize [op]} native filters
(def ^:const OP-EQ 0)
(def ^:const OP-NE 1)
(def ^:const OP-LT 2)
(def ^:const OP-LE 3)
(def ^:const OP-GT 4)
(def ^:const OP-GE 5)

;; Chez Scheme fixnum safe bounds for borrowed ^longs (-2^60 .. 2^60-1)
(def ^:private FIXNUM-MIN -1152921504606846976)
(def ^:private FIXNUM-MAX  1152921504606846975)

;; IEEE 754 double exact integer bounds (-2^53 .. 2^53)
(def ^:private EXACT-DOUBLE-INT-MIN -9007199254740992)
(def ^:private EXACT-DOUBLE-INT-MAX  9007199254740992)

(def ^:private DENSE-GROUP-LIMIT 65536)

(def ^:private dummy-longs (long-array 1))
(def ^:private dummy-doubles (double-array 1))

;; ---------------------------------------------------------------------------
;; Low-level native helpers (all AOT defnative — valid in JIT and jolt build)

(defnative valid-row? [null-bits has-nulls i]
  (if (zero? has-nulls)
    true
    (let [w (bit-shift-right i 5)
          b (bit-and i 31)]
      (not (zero? (bit-and (aget null-bits w) (bit-shift-left 1 b)))))))

(defnative hash-i64 [x]
  ;; Overflow-free 64-bit mixing: mix low 30 bits and high 31 bits independently
  ;; with distinct odd 31-bit constants (< 2^31). Max product < 2^62 < 2^63 - 1.
  (let [lo (bit-and x 1073741823)
        hi (bit-xor (bit-and (unsigned-bit-shift-right x 30) 2147483647)
                    (unsigned-bit-shift-right x 61))
        a  (* (bit-xor lo 613566757) 1597334677)
        b  (* (bit-xor hi 1431655765) 1812433253)
        m0 (bit-xor a b)
        m1 (bit-xor m0 (unsigned-bit-shift-right m0 30))
        m2 (* (bit-and m1 1073741823) 1640531527)
        m3 (bit-xor m2 (unsigned-bit-shift-right m2 16))]
    (bit-and m3 2147483647)))

(defnative hash-i64-2 [x]
  ;; Independent second 64-bit hash for HLL rank estimation (distinct odd 31-bit multipliers).
  (let [lo (bit-and x 1073741823)
        hi (bit-xor (bit-and (unsigned-bit-shift-right x 30) 2147483647)
                    (unsigned-bit-shift-right x 61))
        a  (* (bit-xor lo 739150243) 1327217885)
        b  (* (bit-xor hi 1717986917) 1971047981)
        m0 (bit-xor a b)
        m1 (bit-xor m0 (unsigned-bit-shift-right m0 30))
        m2 (* (bit-and m1 1073741823) 1103515245)
        m3 (bit-xor m2 (unsigned-bit-shift-right m2 16))]
    (bit-and m3 2147483647)))

(defnative cmp-long [op a b]
  (if (= op 0)
    (= a b)
    (if (= op 1)
      (not= a b)
      (if (= op 2)
        (< a b)
        (if (= op 3)
          (<= a b)
          (if (= op 4)
            (> a b)
            (>= a b)))))))

(defnative cmp-double [op a b]
  (if (= op 0)
    (= a b)
    (if (= op 1)
      (not= a b)
      (if (= op 2)
        (< a b)
        (if (= op 3)
          (<= a b)
          (if (= op 4)
            (> a b)
            (>= a b)))))))

(defnative zm-long-none? [op mn mx rhs]
  (if (= op 0)
    (or (< rhs mn) (> rhs mx))
    (if (= op 1)
      (and (= mn mx) (= mn rhs))
      (if (= op 2)
        (>= mn rhs)
        (if (= op 3)
          (> mn rhs)
          (if (= op 4)
            (<= mx rhs)
            (< mx rhs)))))))

(defnative zm-long-all? [op mn mx rhs]
  (if (= op 0)
    (and (= mn mx) (= mn rhs))
    (if (= op 1)
      (or (< rhs mn) (> rhs mx))
      (if (= op 2)
        (< mx rhs)
        (if (= op 3)
          (<= mx rhs)
          (if (= op 4)
            (> mn rhs)
            (>= mn rhs)))))))

(defnative zm-double-none? [op mn mx rhs]
  (if (= op 0)
    (or (< rhs mn) (> rhs mx))
    (if (= op 1)
      (and (= mn mx) (= mn rhs))
      (if (= op 2)
        (>= mn rhs)
        (if (= op 3)
          (> mn rhs)
          (if (= op 4)
            (<= mx rhs)
            (< mx rhs)))))))

(defnative zm-double-all? [op mn mx rhs]
  (if (= op 0)
    (and (= mn mx) (= mn rhs))
    (if (= op 1)
      (or (< rhs mn) (> rhs mx))
      (if (= op 2)
        (< mx rhs)
        (if (= op 3)
          (<= mx rhs)
          (if (= op 4)
            (> mn rhs)
            (>= mn rhs)))))))

(defnative clz-30 [x]
  ;; Leading zeros in a 30-bit positive integer (1..30)
  (loop [v x n 0]
    (if (zero? (bit-and v 536870912))
      (if (< n 30)
        (recur (bit-shift-left v 1) (inc n))
        30)
      n)))

;; ---------------------------------------------------------------------------
;; Zone-map construction kernels

(defn- build-int-zonemaps-native!
  [^long n ^longs data ^longs null-bits ^long has-nulls
   ^longs zm-min ^longs zm-max ^longs zm-sum ^longs zm-cnt ^long do-sum]
  (native [^long n ^longs data ^longs null-bits ^long has-nulls
           ^longs zm-min ^longs zm-max ^longs zm-sum ^longs zm-cnt ^long do-sum]
    (let [n-chunks (quot (+ n 1023) 1024)]
      (loop [c 0]
        (when (< c n-chunks)
          (let [start (bit-shift-left c 10)
                end-raw (+ start 1024)
                end (if (< end-raw n) end-raw n)]
            (loop [i start cnt 0 s 0 mn 0 mx 0 has 0]
              (if (< i end)
                (if (valid-row? null-bits has-nulls i)
                  (let [v (aget data i)
                        ns (if (zero? do-sum) 0 (+ s v))]
                    (if (zero? has)
                      (recur (inc i) (inc cnt) ns v v 1)
                      (recur (inc i) (inc cnt) ns
                             (if (< v mn) v mn)
                             (if (> v mx) v mx)
                             1)))
                  (recur (inc i) cnt s mn mx has))
                (do
                  (aset zm-cnt c cnt)
                  (aset zm-min c mn)
                  (aset zm-max c mx)
                  (aset zm-sum c s)))))
          (recur (inc c))))
      n-chunks)))

(defn- build-real-zonemaps-native!
  [^long n ^doubles data ^longs null-bits ^long has-nulls
   ^doubles zm-min ^doubles zm-max ^doubles zm-sum ^longs zm-cnt ^longs zm-has-nan]
  (native [^long n ^doubles data ^longs null-bits ^long has-nulls
           ^doubles zm-min ^doubles zm-max ^doubles zm-sum ^longs zm-cnt ^longs zm-has-nan]
    (let [n-chunks (quot (+ n 1023) 1024)]
      (loop [c 0]
        (when (< c n-chunks)
          (let [start (bit-shift-left c 10)
                end-raw (+ start 1024)
                end (if (< end-raw n) end-raw n)]
            (loop [i start cnt 0 s 0.0 mn 0.0 mx 0.0 has 0 hnan 0]
              (if (< i end)
                (if (valid-row? null-bits has-nulls i)
                  (let [v (aget data i)
                        ns (+ s v)]
                    (if (not (= v v))
                      (recur (inc i) (inc cnt) ns mn mx has 1)
                      (if (zero? has)
                        (recur (inc i) (inc cnt) ns v v 1 hnan)
                        (recur (inc i) (inc cnt) ns
                               (if (< v mn) v mn)
                               (if (> v mx) v mx)
                               1 hnan))))
                  (recur (inc i) cnt s mn mx has hnan))
                (do
                  (aset zm-cnt c cnt)
                  (aset zm-min c (if (zero? has) s mn))
                  (aset zm-max c (if (zero? has) s mx))
                  (aset zm-sum c s)
                  (aset zm-has-nan c hnan)))))
          (recur (inc c))))
      n-chunks)))

;; ---------------------------------------------------------------------------
;; Three-tier morsel filter kernels (^{:specialize [op]})

(defn- filter-long-morsel-native!
  [^long op ^long n ^longs data ^longs null-bits ^long has-nulls
   ^longs zm-min ^longs zm-max ^longs zm-cnt ^long rhs
   ^longs seg-flags ^longs seg-offs ^longs indices]
  (native ^{:specialize [op]}
    [^long op ^long n ^longs data ^longs null-bits ^long has-nulls
     ^longs zm-min ^longs zm-max ^longs zm-cnt ^long rhs
     ^longs seg-flags ^longs seg-offs ^longs indices]
    (let [n-chunks (quot (+ n 1023) 1024)]
      (loop [c 0 out-pos 0 total 0]
        (if (< c n-chunks)
          (let [start (bit-shift-left c 10)
                end-raw (+ start 1024)
                end (if (< end-raw n) end-raw n)
                clen (- end start)
                zcnt (aget zm-cnt c)]
            (aset seg-offs c out-pos)
            (if (zero? zcnt)
              (if (= op 1)
                (do
                  (aset seg-flags c 1)
                  (recur (inc c) out-pos (+ total clen)))
                (do
                  (aset seg-flags c 0)
                  (recur (inc c) out-pos total)))
              (let [mn (aget zm-min c)
                    mx (aget zm-max c)]
                (if (and (or (not= op 1) (= zcnt clen))
                         (zm-long-none? op mn mx rhs))
                  (do
                    (aset seg-flags c 0)
                    (recur (inc c) out-pos total))
                  (if (and (or (= op 1) (= zcnt clen))
                           (zm-long-all? op mn mx rhs))
                    (do
                      (aset seg-flags c 1)
                      (recur (inc c) out-pos (+ total clen)))
                    (let [new-pos
                          (loop [i start pos out-pos]
                            (if (< i end)
                              (if (if (= op 1)
                                    (or (not (valid-row? null-bits has-nulls i))
                                        (not= (aget data i) rhs))
                                    (and (valid-row? null-bits has-nulls i)
                                         (cmp-long op (aget data i) rhs)))
                                (do
                                  (aset indices pos i)
                                  (recur (inc i) (inc pos)))
                                (recur (inc i) pos))
                              pos))
                          matched (- new-pos out-pos)]
                      (if (zero? matched)
                        (do
                          (aset seg-flags c 0)
                          (recur (inc c) out-pos total))
                        (if (= matched clen)
                          (do
                            (aset seg-flags c 1)
                            (recur (inc c) out-pos (+ total clen)))
                          (do
                            (aset seg-flags c 2)
                            (recur (inc c) new-pos (+ total matched)))))))))))
          (do
            (aset seg-offs n-chunks out-pos)
            total))))))

(defn- filter-double-morsel-native!
  [^long op ^long n ^doubles data ^longs null-bits ^long has-nulls
   ^doubles zm-min ^doubles zm-max ^longs zm-cnt ^longs zm-has-nan ^double rhs
   ^longs seg-flags ^longs seg-offs ^longs indices]
  (native ^{:specialize [op]}
    [^long op ^long n ^doubles data ^longs null-bits ^long has-nulls
     ^doubles zm-min ^doubles zm-max ^longs zm-cnt ^longs zm-has-nan ^double rhs
     ^longs seg-flags ^longs seg-offs ^longs indices]
    (let [n-chunks (quot (+ n 1023) 1024)]
      (loop [c 0 out-pos 0 total 0]
        (if (< c n-chunks)
          (let [start (bit-shift-left c 10)
                end-raw (+ start 1024)
                end (if (< end-raw n) end-raw n)
                clen (- end start)
                zcnt (aget zm-cnt c)]
            (aset seg-offs c out-pos)
            (if (zero? zcnt)
              (if (= op 1)
                (do
                  (aset seg-flags c 1)
                  (recur (inc c) out-pos (+ total clen)))
                (do
                  (aset seg-flags c 0)
                  (recur (inc c) out-pos total)))
              (let [mn (aget zm-min c)
                    mx (aget zm-max c)
                    no-nan (zero? (aget zm-has-nan c))]
                (if (and no-nan
                         (or (not= op 1) (= zcnt clen))
                         (zm-double-none? op mn mx rhs))
                  (do
                    (aset seg-flags c 0)
                    (recur (inc c) out-pos total))
                  (if (and no-nan
                           (or (= op 1) (= zcnt clen))
                           (zm-double-all? op mn mx rhs))
                    (do
                      (aset seg-flags c 1)
                      (recur (inc c) out-pos (+ total clen)))
                    (let [new-pos
                          (loop [i start pos out-pos]
                            (if (< i end)
                              (if (if (= op 1)
                                    (or (not (valid-row? null-bits has-nulls i))
                                        (not= (aget data i) rhs))
                                    (and (valid-row? null-bits has-nulls i)
                                         (cmp-double op (aget data i) rhs)))
                                (do
                                  (aset indices pos i)
                                  (recur (inc i) (inc pos)))
                                (recur (inc i) pos))
                              pos))
                          matched (- new-pos out-pos)]
                      (if (zero? matched)
                        (do
                          (aset seg-flags c 0)
                          (recur (inc c) out-pos total))
                        (if (= matched clen)
                          (do
                            (aset seg-flags c 1)
                            (recur (inc c) out-pos (+ total clen)))
                          (do
                            (aset seg-flags c 2)
                            (recur (inc c) new-pos (+ total matched)))))))))))
          (do
            (aset seg-offs n-chunks out-pos)
            total))))))

(defn- refine-long-morsel-native!
  "Intersect an existing rowsel (in-flags/in-offs/in-indices) with a long predicate,
   writing into out-flags/out-offs/out-indices and returning total passing rows."
  [^long op ^long n ^longs data ^longs null-bits ^long has-nulls
   ^longs zm-min ^longs zm-max ^longs zm-cnt ^long rhs
   ^longs in-flags ^longs in-offs ^longs in-indices
   ^longs out-flags ^longs out-offs ^longs out-indices]
  (native ^{:specialize [op]}
    [^long op ^long n ^longs data ^longs null-bits ^long has-nulls
     ^longs zm-min ^longs zm-max ^longs zm-cnt ^long rhs
     ^longs in-flags ^longs in-offs ^longs in-indices
     ^longs out-flags ^longs out-offs ^longs out-indices]
    (let [n-chunks (quot (+ n 1023) 1024)]
      (loop [c 0 out-pos 0 total 0]
        (if (< c n-chunks)
          (let [fl (aget in-flags c)
                start (bit-shift-left c 10)
                end-raw (+ start 1024)
                end (if (< end-raw n) end-raw n)
                clen (- end start)]
            (aset out-offs c out-pos)
            (if (zero? fl)
              (do
                (aset out-flags c 0)
                (recur (inc c) out-pos total))
              (let [zcnt (aget zm-cnt c)]
                (if (zero? zcnt)
                  (if (= op 1)
                    ;; All-null chunk matches OP-NE -> keep input morsel unchanged!
                    (if (= fl 1)
                      (do
                        (aset out-flags c 1)
                        (recur (inc c) out-pos (+ total clen)))
                      (let [s (aget in-offs c)
                            e (aget in-offs (inc c))
                            new-pos (loop [k s p out-pos]
                                      (if (< k e)
                                        (do
                                          (aset out-indices p (aget in-indices k))
                                          (recur (inc k) (inc p)))
                                        p))]
                        (aset out-flags c 2)
                        (recur (inc c) new-pos (+ total (- e s)))))
                    (do
                      (aset out-flags c 0)
                      (recur (inc c) out-pos total)))
                  (let [mn (aget zm-min c)
                        mx (aget zm-max c)]
                    (if (and (or (not= op 1) (= zcnt clen))
                             (zm-long-none? op mn mx rhs))
                      (do
                        (aset out-flags c 0)
                        (recur (inc c) out-pos total))
                      (if (and (or (= op 1) (= zcnt clen))
                               (zm-long-all? op mn mx rhs))
                        ;; Predicate holds for every row in chunk -> keep input morsel!
                        (if (= fl 1)
                          (do
                            (aset out-flags c 1)
                            (recur (inc c) out-pos (+ total clen)))
                          (let [s (aget in-offs c)
                                e (aget in-offs (inc c))
                                new-pos (loop [k s p out-pos]
                                          (if (< k e)
                                            (do
                                              (aset out-indices p (aget in-indices k))
                                              (recur (inc k) (inc p)))
                                            p))]
                            (aset out-flags c 2)
                            (recur (inc c) new-pos (+ total (- e s)))))
                        ;; Partial check
                        (if (= fl 1)
                          (let [new-pos (loop [i start p out-pos]
                                          (if (< i end)
                                            (if (if (= op 1)
                                                  (or (not (valid-row? null-bits has-nulls i))
                                                      (not= (aget data i) rhs))
                                                  (and (valid-row? null-bits has-nulls i)
                                                       (cmp-long op (aget data i) rhs)))
                                              (do
                                                (aset out-indices p i)
                                                (recur (inc i) (inc p)))
                                              (recur (inc i) p))
                                            p))
                                matched (- new-pos out-pos)]
                            (if (zero? matched)
                              (do (aset out-flags c 0) (recur (inc c) out-pos total))
                              (if (= matched clen)
                                (do (aset out-flags c 1) (recur (inc c) out-pos (+ total clen)))
                                (do (aset out-flags c 2) (recur (inc c) new-pos (+ total matched))))))
                          (let [s (aget in-offs c)
                                e (aget in-offs (inc c))
                                new-pos (loop [k s p out-pos]
                                          (if (< k e)
                                            (let [idx (aget in-indices k)]
                                              (if (if (= op 1)
                                                    (or (not (valid-row? null-bits has-nulls idx))
                                                        (not= (aget data idx) rhs))
                                                    (and (valid-row? null-bits has-nulls idx)
                                                         (cmp-long op (aget data idx) rhs)))
                                                (do
                                                  (aset out-indices p idx)
                                                  (recur (inc k) (inc p)))
                                                (recur (inc k) p)))
                                            p))
                                matched (- new-pos out-pos)]
                            (if (zero? matched)
                              (do (aset out-flags c 0) (recur (inc c) out-pos total))
                              (do (aset out-flags c 2) (recur (inc c) new-pos (+ total matched)))))))))))))
          (do
            (aset out-offs n-chunks out-pos)
            total))))))

(defn- refine-double-morsel-native!
  [^long op ^long n ^doubles data ^longs null-bits ^long has-nulls
   ^doubles zm-min ^doubles zm-max ^longs zm-cnt ^longs zm-has-nan ^double rhs
   ^longs in-flags ^longs in-offs ^longs in-indices
   ^longs out-flags ^longs out-offs ^longs out-indices]
  (native ^{:specialize [op]}
    [^long op ^long n ^doubles data ^longs null-bits ^long has-nulls
     ^doubles zm-min ^doubles zm-max ^longs zm-cnt ^longs zm-has-nan ^double rhs
     ^longs in-flags ^longs in-offs ^longs in-indices
     ^longs out-flags ^longs out-offs ^longs out-indices]
    (let [n-chunks (quot (+ n 1023) 1024)]
      (loop [c 0 out-pos 0 total 0]
        (if (< c n-chunks)
          (let [fl (aget in-flags c)
                start (bit-shift-left c 10)
                end-raw (+ start 1024)
                end (if (< end-raw n) end-raw n)
                clen (- end start)]
            (aset out-offs c out-pos)
            (if (zero? fl)
              (do
                (aset out-flags c 0)
                (recur (inc c) out-pos total))
              (let [zcnt (aget zm-cnt c)]
                (if (zero? zcnt)
                  (if (= op 1)
                    (if (= fl 1)
                      (do
                        (aset out-flags c 1)
                        (recur (inc c) out-pos (+ total clen)))
                      (let [s (aget in-offs c)
                            e (aget in-offs (inc c))
                            new-pos (loop [k s p out-pos]
                                      (if (< k e)
                                        (do
                                          (aset out-indices p (aget in-indices k))
                                          (recur (inc k) (inc p)))
                                        p))]
                        (aset out-flags c 2)
                        (recur (inc c) new-pos (+ total (- e s)))))
                    (do
                      (aset out-flags c 0)
                      (recur (inc c) out-pos total)))
                  (let [mn (aget zm-min c)
                        mx (aget zm-max c)
                        no-nan (zero? (aget zm-has-nan c))]
                    (if (and no-nan
                             (or (not= op 1) (= zcnt clen))
                             (zm-double-none? op mn mx rhs))
                      (do
                        (aset out-flags c 0)
                        (recur (inc c) out-pos total))
                      (if (and no-nan
                               (or (= op 1) (= zcnt clen))
                               (zm-double-all? op mn mx rhs))
                        (if (= fl 1)
                          (do
                            (aset out-flags c 1)
                            (recur (inc c) out-pos (+ total clen)))
                          (let [s (aget in-offs c)
                                e (aget in-offs (inc c))
                                new-pos (loop [k s p out-pos]
                                          (if (< k e)
                                            (do
                                              (aset out-indices p (aget in-indices k))
                                              (recur (inc k) (inc p)))
                                            p))]
                            (aset out-flags c 2)
                            (recur (inc c) new-pos (+ total (- e s)))))
                        (if (= fl 1)
                          (let [new-pos (loop [i start p out-pos]
                                          (if (< i end)
                                            (if (if (= op 1)
                                                  (or (not (valid-row? null-bits has-nulls i))
                                                      (not= (aget data i) rhs))
                                                  (and (valid-row? null-bits has-nulls i)
                                                       (cmp-double op (aget data i) rhs)))
                                              (do
                                                (aset out-indices p i)
                                                (recur (inc i) (inc p)))
                                              (recur (inc i) p))
                                            p))
                                matched (- new-pos out-pos)]
                            (if (zero? matched)
                              (do (aset out-flags c 0) (recur (inc c) out-pos total))
                              (if (= matched clen)
                                (do (aset out-flags c 1) (recur (inc c) out-pos (+ total clen)))
                                (do (aset out-flags c 2) (recur (inc c) new-pos (+ total matched))))))
                          (let [s (aget in-offs c)
                                e (aget in-offs (inc c))
                                new-pos (loop [k s p out-pos]
                                          (if (< k e)
                                            (let [idx (aget in-indices k)]
                                              (if (if (= op 1)
                                                    (or (not (valid-row? null-bits has-nulls idx))
                                                        (not= (aget data idx) rhs))
                                                    (and (valid-row? null-bits has-nulls idx)
                                                         (cmp-double op (aget data idx) rhs)))
                                                (do
                                                  (aset out-indices p idx)
                                                  (recur (inc k) (inc p)))
                                                (recur (inc k) p)))
                                            p))
                                matched (- new-pos out-pos)]
                            (if (zero? matched)
                              (do (aset out-flags c 0) (recur (inc c) out-pos total))
                              (do (aset out-flags c 2) (recur (inc c) new-pos (+ total matched)))))))))))))
          (do
            (aset out-offs n-chunks out-pos)
            total))))))

(defn- filter-code-bitset-morsel-native!
  "Filter a dense dictionary/int column against a 32-bit-per-word code membership bitset."
  [^long n ^longs codes ^longs null-bits ^long has-nulls
   ^longs code-bits ^long max-code
   ^longs seg-flags ^longs seg-offs ^longs indices]
  (native [^long n ^longs codes ^longs null-bits ^long has-nulls
           ^longs code-bits ^long max-code
           ^longs seg-flags ^longs seg-offs ^longs indices]
    (let [n-chunks (quot (+ n 1023) 1024)]
      (loop [c 0 out-pos 0 total 0]
        (if (< c n-chunks)
          (let [start (bit-shift-left c 10)
                end-raw (+ start 1024)
                end (if (< end-raw n) end-raw n)
                clen (- end start)]
            (aset seg-offs c out-pos)
            (let [new-pos
                  (loop [i start pos out-pos]
                    (if (< i end)
                      (if (valid-row? null-bits has-nulls i)
                        (let [code (aget codes i)]
                          (if (and (>= code 0) (<= code max-code)
                                   (not (zero? (bit-and (aget code-bits (bit-shift-right code 5))
                                                        (bit-shift-left 1 (bit-and code 31))))))
                            (do
                              (aset indices pos i)
                              (recur (inc i) (inc pos)))
                            (recur (inc i) pos)))
                        (recur (inc i) pos))
                      pos))
                  matched (- new-pos out-pos)]
              (if (zero? matched)
                (do (aset seg-flags c 0) (recur (inc c) out-pos total))
                (if (= matched clen)
                  (do (aset seg-flags c 1) (recur (inc c) out-pos (+ total clen)))
                  (do (aset seg-flags c 2) (recur (inc c) new-pos (+ total matched)))))))
          (do
            (aset seg-offs n-chunks out-pos)
            total))))))

(defn- rowsel-or-native!
  "Union two rowsels (a OR b) into out-flags/out-offs/out-indices."
  [^long n
   ^longs a-flags ^longs a-offs ^longs a-idx
   ^longs b-flags ^longs b-offs ^longs b-idx
   ^longs out-flags ^longs out-offs ^longs out-idx]
  (native [^long n
           ^longs a-flags ^longs a-offs ^longs a-idx
           ^longs b-flags ^longs b-offs ^longs b-idx
           ^longs out-flags ^longs out-offs ^longs out-idx]
    (let [n-chunks (quot (+ n 1023) 1024)]
      (loop [c 0 out-pos 0 total 0]
        (if (< c n-chunks)
          (let [fa (aget a-flags c)
                fb (aget b-flags c)
                start (bit-shift-left c 10)
                end-raw (+ start 1024)
                end (if (< end-raw n) end-raw n)
                clen (- end start)]
            (aset out-offs c out-pos)
            (if (or (= fa 1) (= fb 1))
              (do (aset out-flags c 1) (recur (inc c) out-pos (+ total clen)))
              (if (and (zero? fa) (zero? fb))
                (do (aset out-flags c 0) (recur (inc c) out-pos total))
                (if (zero? fa)
                  (let [s (aget b-offs c) e (aget b-offs (inc c))
                        np (loop [k s p out-pos]
                             (if (< k e)
                               (do (aset out-idx p (aget b-idx k)) (recur (inc k) (inc p)))
                               p))]
                    (aset out-flags c 2)
                    (recur (inc c) np (+ total (- e s))))
                  (if (zero? fb)
                    (let [s (aget a-offs c) e (aget a-offs (inc c))
                          np (loop [k s p out-pos]
                               (if (< k e)
                                 (do (aset out-idx p (aget a-idx k)) (recur (inc k) (inc p)))
                                 p))]
                      (aset out-flags c 2)
                      (recur (inc c) np (+ total (- e s))))
                    ;; Sorted merge of two MIX index slices (both strictly ascending!)
                    (let [sa (aget a-offs c) ea (aget a-offs (inc c))
                          sb (aget b-offs c) eb (aget b-offs (inc c))
                          np (loop [ia sa ib sb p out-pos]
                               (if (and (< ia ea) (< ib eb))
                                 (let [va (aget a-idx ia) vb (aget b-idx ib)]
                                   (if (< va vb)
                                     (do (aset out-idx p va) (recur (inc ia) ib (inc p)))
                                     (if (< vb va)
                                       (do (aset out-idx p vb) (recur ia (inc ib) (inc p)))
                                       (do (aset out-idx p va) (recur (inc ia) (inc ib) (inc p))))))
                                 (if (< ia ea)
                                   (do (aset out-idx p (aget a-idx ia)) (recur (inc ia) ib (inc p)))
                                   (if (< ib eb)
                                     (do (aset out-idx p (aget b-idx ib)) (recur ia (inc ib) (inc p)))
                                     p))))
                          matched (- np out-pos)]
                      (if (= matched clen)
                        (do (aset out-flags c 1) (recur (inc c) out-pos (+ total clen)))
                        (do (aset out-flags c 2) (recur (inc c) np (+ total matched))))))))))
          (do
            (aset out-offs n-chunks out-pos)
            total))))))

(defn- rowsel-and-native!
  "Intersect two rowsels (a AND b) into out-flags/out-offs/out-indices."
  [^long n
   ^longs a-flags ^longs a-offs ^longs a-idx
   ^longs b-flags ^longs b-offs ^longs b-idx
   ^longs out-flags ^longs out-offs ^longs out-idx]
  (native [^long n
           ^longs a-flags ^longs a-offs ^longs a-idx
           ^longs b-flags ^longs b-offs ^longs b-idx
           ^longs out-flags ^longs out-offs ^longs out-idx]
    (let [n-chunks (quot (+ n 1023) 1024)]
      (loop [c 0 out-pos 0 total 0]
        (if (< c n-chunks)
          (let [fa (aget a-flags c)
                fb (aget b-flags c)
                start (bit-shift-left c 10)
                end-raw (+ start 1024)
                end (if (< end-raw n) end-raw n)
                clen (- end start)]
            (aset out-offs c out-pos)
            (if (or (zero? fa) (zero? fb))
              (do (aset out-flags c 0) (recur (inc c) out-pos total))
              (if (and (= fa 1) (= fb 1))
                (do (aset out-flags c 1) (recur (inc c) out-pos (+ total clen)))
                (if (= fa 1)
                  (let [s (aget b-offs c) e (aget b-offs (inc c))
                        np (loop [k s p out-pos]
                             (if (< k e)
                               (do (aset out-idx p (aget b-idx k)) (recur (inc k) (inc p)))
                               p))]
                    (aset out-flags c 2)
                    (recur (inc c) np (+ total (- e s))))
                  (if (= fb 1)
                    (let [s (aget a-offs c) e (aget a-offs (inc c))
                          np (loop [k s p out-pos]
                               (if (< k e)
                                 (do (aset out-idx p (aget a-idx k)) (recur (inc k) (inc p)))
                                 p))]
                      (aset out-flags c 2)
                      (recur (inc c) np (+ total (- e s))))
                    ;; Sorted two-pointer intersection of two MIX index slices
                    (let [sa (aget a-offs c) ea (aget a-offs (inc c))
                          sb (aget b-offs c) eb (aget b-offs (inc c))
                          np (loop [ia sa ib sb p out-pos]
                               (if (and (< ia ea) (< ib eb))
                                 (let [va (aget a-idx ia) vb (aget b-idx ib)]
                                   (if (< va vb)
                                     (recur (inc ia) ib p)
                                     (if (< vb va)
                                       (recur ia (inc ib) p)
                                       (do (aset out-idx p va) (recur (inc ia) (inc ib) (inc p))))))
                                 p))
                          matched (- np out-pos)]
                      (if (zero? matched)
                        (do (aset out-flags c 0) (recur (inc c) out-pos total))
                        (do (aset out-flags c 2) (recur (inc c) np (+ total matched))))))))))
          (do
            (aset out-offs n-chunks out-pos)
            total))))))

(defn- rowsel-not-native!
  "Complement a rowsel over 0..n-1."
  [^long n ^longs in-flags ^longs in-offs ^longs in-idx
   ^longs out-flags ^longs out-offs ^longs out-idx]
  (native [^long n ^longs in-flags ^longs in-offs ^longs in-idx
           ^longs out-flags ^longs out-offs ^longs out-idx]
    (let [n-chunks (quot (+ n 1023) 1024)]
      (loop [c 0 out-pos 0 total 0]
        (if (< c n-chunks)
          (let [fl (aget in-flags c)
                start (bit-shift-left c 10)
                end-raw (+ start 1024)
                end (if (< end-raw n) end-raw n)
                clen (- end start)]
            (aset out-offs c out-pos)
            (if (zero? fl)
              (do (aset out-flags c 1) (recur (inc c) out-pos (+ total clen)))
              (if (= fl 1)
                (do (aset out-flags c 0) (recur (inc c) out-pos total))
                (let [s (aget in-offs c) e (aget in-offs (inc c))
                      np (loop [i start k s p out-pos]
                           (if (< i end)
                             (if (and (< k e) (= i (aget in-idx k)))
                               (recur (inc i) (inc k) p)
                               (do (aset out-idx p i) (recur (inc i) k (inc p))))
                             p))
                      matched (- np out-pos)]
                  (if (zero? matched)
                    (do (aset out-flags c 0) (recur (inc c) out-pos total))
                    (if (= matched clen)
                      (do (aset out-flags c 1) (recur (inc c) out-pos (+ total clen)))
                      (do (aset out-flags c 2) (recur (inc c) np (+ total matched)))))))))
          (do
            (aset out-offs n-chunks out-pos)
            total))))))

;; ---------------------------------------------------------------------------
;; Zone-map & rowsel aggregate kernels

(defn- agg-long-rowsel-native!
  "Compute [count, sum, min, max] into `out` (length 4) over a rowsel (or whole
   table when use-sel = 0). Uses O(1) zone maps for SEG_ALL chunks and skips
   SEG_NONE chunks. When do-sum = 0, skips summing (used on overflow fallback)."
  [^long n ^longs data ^longs null-bits ^long has-nulls
   ^longs zm-min ^longs zm-max ^longs zm-sum ^longs zm-cnt ^long zm-sum-ok
   ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices
   ^long do-sum ^longs out]
  (native [^long n ^longs data ^longs null-bits ^long has-nulls
           ^longs zm-min ^longs zm-max ^longs zm-sum ^longs zm-cnt ^long zm-sum-ok
           ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices
           ^long do-sum ^longs out]
    (aset out 0 0)
    (aset out 1 0)
    (aset out 2 0)
    (aset out 3 0)
    (let [n-chunks (quot (+ n 1023) 1024)]
      (loop [c 0]
        (when (< c n-chunks)
          (let [fl (if (zero? use-sel) 1 (aget seg-flags c))]
            (when (not (zero? fl))
              (let [cnt0 (aget out 0)
                    s0 (aget out 1)
                    mn0 (aget out 2)
                    mx0 (aget out 3)
                    has0 (if (pos? cnt0) 1 0)]
                (if (and (= fl 1) (or (zero? do-sum) (not (zero? zm-sum-ok))))
                  (let [zc (aget zm-cnt c)]
                    (when (pos? zc)
                      (let [zmn (aget zm-min c)
                            zmx (aget zm-max c)]
                        (aset out 0 (+ cnt0 zc))
                        (when (not (zero? do-sum))
                          (aset out 1 (+ s0 (aget zm-sum c))))
                        (if (zero? has0)
                          (do (aset out 2 zmn) (aset out 3 zmx))
                          (do (when (< zmn mn0) (aset out 2 zmn))
                              (when (> zmx mx0) (aset out 3 zmx)))))))
                  (if (= fl 1)
                    (let [start (bit-shift-left c 10)
                          end-raw (+ start 1024)
                          end (if (< end-raw n) end-raw n)]
                      (loop [i start c2 cnt0 s2 s0 mn2 mn0 mx2 mx0 h2 has0]
                        (if (< i end)
                          (if (valid-row? null-bits has-nulls i)
                            (let [v (aget data i)
                                  ns (if (zero? do-sum) 0 (+ s2 v))]
                              (if (zero? h2)
                                (recur (inc i) (inc c2) ns v v 1)
                                (recur (inc i) (inc c2) ns
                                       (if (< v mn2) v mn2)
                                       (if (> v mx2) v mx2)
                                       1)))
                            (recur (inc i) c2 s2 mn2 mx2 h2))
                          (do (aset out 0 c2)
                              (aset out 1 s2)
                              (aset out 2 mn2)
                              (aset out 3 mx2)))))
                    (let [st (aget seg-offs c)
                          en (aget seg-offs (inc c))]
                      (loop [k st c2 cnt0 s2 s0 mn2 mn0 mx2 mx0 h2 has0]
                        (if (< k en)
                          (let [idx (aget indices k)]
                            (if (valid-row? null-bits has-nulls idx)
                              (let [v (aget data idx)
                                    ns (if (zero? do-sum) 0 (+ s2 v))]
                                (if (zero? h2)
                                  (recur (inc k) (inc c2) ns v v 1)
                                  (recur (inc k) (inc c2) ns
                                         (if (< v mn2) v mn2)
                                         (if (> v mx2) v mx2)
                                         1)))
                              (recur (inc k) c2 s2 mn2 mx2 h2)))
                          (do (aset out 0 c2)
                              (aset out 1 s2)
                              (aset out 2 mn2)
                              (aset out 3 mx2))))))))))
          (recur (inc c))))
      (aget out 0))))

(defn- agg-double-rowsel-native!
  "Compute count into out-cnt[0] and [sum, min, max] into out-d (length 3).
   Propagates NaN order-independently across sum/min/max on both fl=1 and fl=2 paths."
  [^long n ^doubles data ^longs null-bits ^long has-nulls
   ^doubles zm-min ^doubles zm-max ^doubles zm-sum ^longs zm-cnt ^longs zm-has-nan
   ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices
   ^longs out-cnt ^doubles out-d]
  (native [^long n ^doubles data ^longs null-bits ^long has-nulls
           ^doubles zm-min ^doubles zm-max ^doubles zm-sum ^longs zm-cnt ^longs zm-has-nan
           ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices
           ^longs out-cnt ^doubles out-d]
    (aset out-cnt 0 0)
    (aset out-d 0 0.0)
    (aset out-d 1 0.0)
    (aset out-d 2 0.0)
    (let [n-chunks (quot (+ n 1023) 1024)]
      (loop [c 0]
        (when (< c n-chunks)
          (let [fl (if (zero? use-sel) 1 (aget seg-flags c))]
            (when (not (zero? fl))
              (let [cnt0 (aget out-cnt 0)
                    s0 (aget out-d 0)
                    mn0 (aget out-d 1)
                    mx0 (aget out-d 2)
                    has0 (if (pos? cnt0) 1 0)]
                (if (= fl 1)
                  (let [zc (aget zm-cnt c)]
                    (when (pos? zc)
                      (let [zsum (aget zm-sum c)
                            hnan (not (zero? (aget zm-has-nan c)))
                            zmn (if hnan zsum (aget zm-min c))
                            zmx (if hnan zsum (aget zm-max c))]
                        (aset out-cnt 0 (+ cnt0 zc))
                        (aset out-d 0 (+ s0 zsum))
                        (if (zero? has0)
                          (do (aset out-d 1 zmn) (aset out-d 2 zmx))
                          (do (when (and (= mn0 mn0) (or (not (= zmn zmn)) (< zmn mn0)))
                                (aset out-d 1 zmn))
                              (when (and (= mx0 mx0) (or (not (= zmx zmx)) (> zmx mx0)))
                                (aset out-d 2 zmx)))))))
                  (let [st (aget seg-offs c)
                        en (aget seg-offs (inc c))]
                    (loop [k st c2 cnt0 s2 s0 mn2 mn0 mx2 mx0 h2 has0]
                      (if (< k en)
                        (let [idx (aget indices k)]
                          (if (valid-row? null-bits has-nulls idx)
                            (let [v (aget data idx)
                                  ns (+ s2 v)]
                              (if (zero? h2)
                                (recur (inc k) (inc c2) ns v v 1)
                                (recur (inc k) (inc c2) ns
                                       (if (not (= mn2 mn2)) mn2 (if (or (not (= v v)) (< v mn2)) v mn2))
                                       (if (not (= mx2 mx2)) mx2 (if (or (not (= v v)) (> v mx2)) v mx2))
                                       1)))
                            (recur (inc k) c2 s2 mn2 mx2 h2)))
                        (do (aset out-cnt 0 c2)
                            (aset out-d 0 s2)
                            (aset out-d 1 mn2)
                            (aset out-d 2 mx2)))))))))
          (recur (inc c))))
      (aget out-cnt 0))))

;; ---------------------------------------------------------------------------
;; Dense direct-index group-by + mixed-radix composite key packing

(defn- pack-composite2-native!
  "Pack two bounded-domain columns into gid = (k0 - off0) * stride1 + (k1 - off1).
   Null keys encode as null-slot (stride0 * stride1)."
  [^long n ^longs c0 ^longs nb0 ^long hn0 ^long off0 ^long s0
   ^longs c1 ^longs nb1 ^long hn1 ^long off1 ^long s1
   ^longs out-gids]
  (native [^long n ^longs c0 ^longs nb0 ^long hn0 ^long off0 ^long s0
           ^longs c1 ^longs nb1 ^long hn1 ^long off1 ^long s1
           ^longs out-gids]
    (let [null0 s0
          null1 s1
          str1 (inc s1)]
      (loop [i 0]
        (when (< i n)
          (let [g0 (if (valid-row? nb0 hn0 i) (- (aget c0 i) off0) null0)
                g1 (if (valid-row? nb1 hn1 i) (- (aget c1 i) off1) null1)]
            (aset out-gids i (+ (* g0 str1) g1)))
          (recur (inc i))))
      n)))

(defn- groupby-dense-count-native!
  "Count rows per dense group ID 0..ngroups-1 (gids[i] - g-offset, null -> ngroups-1)."
  [^long n ^longs gids ^longs g-nb ^long g-hn ^long g-off ^long null-gid
   ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices
   ^longs row-cnt]
  (native [^long n ^longs gids ^longs g-nb ^long g-hn ^long g-off ^long null-gid
           ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices
           ^longs row-cnt]
    (let [n-chunks (quot (+ n 1023) 1024)]
      (loop [c 0]
        (when (< c n-chunks)
          (let [fl (if (zero? use-sel) 1 (aget seg-flags c))]
            (when (not (zero? fl))
              (if (= fl 1)
                (let [start (bit-shift-left c 10)
                      end-raw (+ start 1024)
                      end (if (< end-raw n) end-raw n)]
                  (loop [i start]
                    (when (< i end)
                      (let [g (if (valid-row? g-nb g-hn i) (- (aget gids i) g-off) null-gid)]
                        (aset row-cnt g (inc (aget row-cnt g))))
                      (recur (inc i)))))
                (let [st (aget seg-offs c)
                      en (aget seg-offs (inc c))]
                  (loop [k st]
                    (when (< k en)
                      (let [idx (aget indices k)
                            g (if (valid-row? g-nb g-hn idx) (- (aget gids idx) g-off) null-gid)]
                        (aset row-cnt g (inc (aget row-cnt g))))
                      (recur (inc k))))))))
          (recur (inc c))))
      n)))

(defn- groupby-dense-nonnull-count-native!
  "Count non-null rows of a :dict/:bool value column per dense group ID."
  [^long n ^longs gids ^longs g-nb ^long g-hn ^long g-off ^long null-gid
   ^longs v-nb ^long v-hn
   ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices
   ^longs vcnt]
  (native [^long n ^longs gids ^longs g-nb ^long g-hn ^long g-off ^long null-gid
           ^longs v-nb ^long v-hn
           ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices
           ^longs vcnt]
    (let [n-chunks (quot (+ n 1023) 1024)]
      (loop [c 0]
        (when (< c n-chunks)
          (let [fl (if (zero? use-sel) 1 (aget seg-flags c))]
            (when (not (zero? fl))
              (if (= fl 1)
                (let [start (bit-shift-left c 10)
                      end-raw (+ start 1024)
                      end (if (< end-raw n) end-raw n)]
                  (loop [i start]
                    (when (< i end)
                      (when (valid-row? v-nb v-hn i)
                        (let [g (if (valid-row? g-nb g-hn i) (- (aget gids i) g-off) null-gid)]
                          (aset vcnt g (inc (aget vcnt g)))))
                      (recur (inc i)))))
                (let [st (aget seg-offs c)
                      en (aget seg-offs (inc c))]
                  (loop [k st]
                    (when (< k en)
                      (let [idx (aget indices k)]
                        (when (valid-row? v-nb v-hn idx)
                          (let [g (if (valid-row? g-nb g-hn idx) (- (aget gids idx) g-off) null-gid)]
                            (aset vcnt g (inc (aget vcnt g))))))
                      (recur (inc k))))))))
          (recur (inc c))))
      n)))

(defn- groupby-dense-long-native!
  "Single-pass dense direct-index group-by for a :int value column: populates
   vcnt[g], vsum[g], vmin[g], vmax[g] with zero hashing."
  [^long n ^longs gids ^longs g-nb ^long g-hn ^long g-off ^long null-gid
   ^longs vals ^longs v-nb ^long v-hn
   ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices
   ^long do-sum ^longs vcnt ^longs vsum ^longs vmin ^longs vmax]
  (native [^long n ^longs gids ^longs g-nb ^long g-hn ^long g-off ^long null-gid
           ^longs vals ^longs v-nb ^long v-hn
           ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices
           ^long do-sum ^longs vcnt ^longs vsum ^longs vmin ^longs vmax]
    (let [n-chunks (quot (+ n 1023) 1024)]
      (loop [c 0]
        (when (< c n-chunks)
          (let [fl (if (zero? use-sel) 1 (aget seg-flags c))]
            (when (not (zero? fl))
              (if (= fl 1)
                (let [start (bit-shift-left c 10)
                      end-raw (+ start 1024)
                      end (if (< end-raw n) end-raw n)]
                  (loop [i start]
                    (when (< i end)
                      (when (valid-row? v-nb v-hn i)
                        (let [g (if (valid-row? g-nb g-hn i) (- (aget gids i) g-off) null-gid)
                              v (aget vals i)
                              prev (aget vcnt g)]
                          (aset vcnt g (inc prev))
                          (when (not (zero? do-sum))
                            (aset vsum g (+ (aget vsum g) v)))
                          (if (zero? prev)
                            (do (aset vmin g v) (aset vmax g v))
                            (do (when (< v (aget vmin g)) (aset vmin g v))
                                (when (> v (aget vmax g)) (aset vmax g v))))))
                      (recur (inc i)))))
                (let [st (aget seg-offs c)
                      en (aget seg-offs (inc c))]
                  (loop [k st]
                    (when (< k en)
                      (let [idx (aget indices k)]
                        (when (valid-row? v-nb v-hn idx)
                          (let [g (if (valid-row? g-nb g-hn idx) (- (aget gids idx) g-off) null-gid)
                                v (aget vals idx)
                                prev (aget vcnt g)]
                            (aset vcnt g (inc prev))
                            (when (not (zero? do-sum))
                              (aset vsum g (+ (aget vsum g) v)))
                            (if (zero? prev)
                              (do (aset vmin g v) (aset vmax g v))
                              (do (when (< v (aget vmin g)) (aset vmin g v))
                                  (when (> v (aget vmax g)) (aset vmax g v)))))))
                      (recur (inc k))))))))
          (recur (inc c))))
      n)))

(defn- groupby-dense-double-native!
  "Single-pass dense direct-index group-by for a :real value column."
  [^long n ^longs gids ^longs g-nb ^long g-hn ^long g-off ^long null-gid
   ^doubles vals ^longs v-nb ^long v-hn
   ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices
   ^longs vcnt ^doubles vsum ^doubles vmin ^doubles vmax]
  (native [^long n ^longs gids ^longs g-nb ^long g-hn ^long g-off ^long null-gid
           ^doubles vals ^longs v-nb ^long v-hn
           ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices
           ^longs vcnt ^doubles vsum ^doubles vmin ^doubles vmax]
    (let [n-chunks (quot (+ n 1023) 1024)]
      (loop [c 0]
        (when (< c n-chunks)
          (let [fl (if (zero? use-sel) 1 (aget seg-flags c))]
            (when (not (zero? fl))
              (if (= fl 1)
                (let [start (bit-shift-left c 10)
                      end-raw (+ start 1024)
                      end (if (< end-raw n) end-raw n)]
                  (loop [i start]
                    (when (< i end)
                      (when (valid-row? v-nb v-hn i)
                        (let [g (if (valid-row? g-nb g-hn i) (- (aget gids i) g-off) null-gid)
                              v (aget vals i)
                              prev (aget vcnt g)]
                          (aset vcnt g (inc prev))
                          (aset vsum g (+ (aget vsum g) v))
                          (if (zero? prev)
                            (do (aset vmin g v) (aset vmax g v))
                            (do (when (< v (aget vmin g)) (aset vmin g v))
                                (when (> v (aget vmax g)) (aset vmax g v))))))
                      (recur (inc i)))))
                (let [st (aget seg-offs c)
                      en (aget seg-offs (inc c))]
                  (loop [k st]
                    (when (< k en)
                      (let [idx (aget indices k)]
                        (when (valid-row? v-nb v-hn idx)
                          (let [g (if (valid-row? g-nb g-hn idx) (- (aget gids idx) g-off) null-gid)
                                v (aget vals idx)
                                prev (aget vcnt g)]
                            (aset vcnt g (inc prev))
                            (aset vsum g (+ (aget vsum g) v))
                            (if (zero? prev)
                              (do (aset vmin g v) (aset vmax g v))
                              (do (when (< v (aget vmin g)) (aset vmin g v))
                                  (when (> v (aget vmax g)) (aset vmax g v)))))))
                      (recur (inc k))))))))
          (recur (inc c))))
      n)))

;; ---------------------------------------------------------------------------
;; Fused filter + bounded-heap Top-K with chunk-extremum bound pruning

(defnative topk-long-worse? [desc a-val a-row b-val b-row]
  ;; True when candidate A is strictly worse (should sit closer to heap root 0)
  ;; than B. For asc: larger value is worse; for desc: smaller value is worse.
  ;; Ties broken deterministically by row index (larger row index is worse).
  (if (zero? desc)
    (or (> a-val b-val) (and (= a-val b-val) (> a-row b-row)))
    (or (< a-val b-val) (and (= a-val b-val) (> a-row b-row)))))

(defnative topk-long-sift-down! [desc sz hvals hrows k r]
  (loop [i 0]
    (let [l (inc (bit-shift-left i 1))
          rr (inc l)]
      (if (< l sz)
        (let [best (if (and (< rr sz)
                            (topk-long-worse? desc (aget hvals rr) (aget hrows rr)
                                              (aget hvals l) (aget hrows l)))
                     rr l)
              bv (aget hvals best)
              br (aget hrows best)]
          (if (topk-long-worse? desc bv br k r)
            (do
              (aset hvals i bv)
              (aset hrows i br)
              (recur best))
            (do
              (aset hvals i k)
              (aset hrows i r))))
        (do
          (aset hvals i k)
          (aset hrows i r))))))

(defnative topk-long-push! [desc cap sz hvals hrows v r]
  (if (< sz cap)
    (do
      (loop [i sz]
        (if (pos? i)
          (let [p (bit-shift-right (dec i) 1)
                pv (aget hvals p)
                pr (aget hrows p)]
            (if (topk-long-worse? desc v r pv pr)
              (do
                (aset hvals i pv)
                (aset hrows i pr)
                (recur p))
              (do
                (aset hvals i v)
                (aset hrows i r))))
          (do
            (aset hvals 0 v)
            (aset hrows 0 r))))
      (inc sz))
    (do
      ;; Insert only if strictly better than root (worst)
      (when (topk-long-worse? desc (aget hvals 0) (aget hrows 0) v r)
        (topk-long-sift-down! desc cap hvals hrows v r))
      sz)))

(defn- topk-long-native!
  "Bounded-heap Top-K over a :int column with optional rowsel and O(1) chunk
   extremum pruning. Writes exact sorted winning row indices into `out-rows`
   and returns count written (<= cap)."
  [^long n ^longs data ^longs null-bits ^long has-nulls
   ^longs zm-min ^longs zm-max ^longs zm-cnt
   ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices
   ^long cap ^long desc ^longs out-rows]
  (native [^long n ^longs data ^longs null-bits ^long has-nulls
           ^longs zm-min ^longs zm-max ^longs zm-cnt
           ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices
           ^long cap ^long desc ^longs out-rows]
    (if (<= cap 0)
      0
      (let [hvals (long-array cap)
            hrows (long-array cap)
            n-chunks (quot (+ n 1023) 1024)
            hsize
            (loop [c 0 sz 0]
              (if (< c n-chunks)
                (let [fl (if (zero? use-sel) 1 (aget seg-flags c))]
                  (if (or (zero? fl) (zero? (aget zm-cnt c)))
                    (recur (inc c) sz)
                    ;; Chunk-extremum bound pruning once heap is full!
                    (let [skip? (if (= sz cap)
                                  (let [bound (aget hvals 0)]
                                    (if (zero? desc)
                                      (> (aget zm-min c) bound)
                                      (< (aget zm-max c) bound)))
                                  false)]
                      (if skip?
                        (recur (inc c) sz)
                        (if (= fl 1)
                          (let [start (bit-shift-left c 10)
                                end-raw (+ start 1024)
                                end (if (< end-raw n) end-raw n)
                                nsz (loop [i start s sz]
                                      (if (< i end)
                                        (if (valid-row? null-bits has-nulls i)
                                          (recur (inc i) (topk-long-push! desc cap s hvals hrows (aget data i) i))
                                          (recur (inc i) s))
                                        s))]
                            (recur (inc c) nsz))
                          (let [st (aget seg-offs c)
                                en (aget seg-offs (inc c))
                                nsz (loop [k st s sz]
                                      (if (< k en)
                                        (let [idx (aget indices k)]
                                          (if (valid-row? null-bits has-nulls idx)
                                            (recur (inc k) (topk-long-push! desc cap s hvals hrows (aget data idx) idx))
                                            (recur (inc k) s)))
                                        s))]
                            (recur (inc c) nsz)))))))
                sz))]
        ;; Extract heap in reverse -> exact ascending/descending order
        (loop [rem hsize]
          (when (pos? rem)
            (let [r1 (dec rem)]
              (aset out-rows r1 (aget hrows 0))
              (when (pos? r1)
                (topk-long-sift-down! desc r1 hvals hrows (aget hvals r1) (aget hrows r1)))
              (recur r1))))
        hsize))))

(defnative topk-double-worse? [desc a-val a-row b-val b-row]
  (let [a-nan (not (= a-val a-val))
        b-nan (not (= b-val b-val))]
    (if a-nan
      (if b-nan
        (> a-row b-row)
        (zero? desc))
      (if b-nan
        (not (zero? desc))
        (if (zero? desc)
          (or (> a-val b-val) (and (= a-val b-val) (> a-row b-row)))
          (or (< a-val b-val) (and (= a-val b-val) (> a-row b-row))))))))

(defnative topk-double-sift-down! [desc sz hvals hrows k r]
  (loop [i 0]
    (let [l (inc (bit-shift-left i 1))
          rr (inc l)]
      (if (< l sz)
        (let [best (if (and (< rr sz)
                            (topk-double-worse? desc (aget hvals rr) (aget hrows rr)
                                                (aget hvals l) (aget hrows l)))
                     rr l)
              bv (aget hvals best)
              br (aget hrows best)]
          (if (topk-double-worse? desc bv br k r)
            (do
              (aset hvals i bv)
              (aset hrows i br)
              (recur best))
            (do
              (aset hvals i k)
              (aset hrows i r))))
        (do
          (aset hvals i k)
          (aset hrows i r))))))

(defnative topk-double-push! [desc cap sz hvals hrows v r]
  (if (< sz cap)
    (do
      (loop [i sz]
        (if (pos? i)
          (let [p (bit-shift-right (dec i) 1)
                pv (aget hvals p)
                pr (aget hrows p)]
            (if (topk-double-worse? desc v r pv pr)
              (do
                (aset hvals i pv)
                (aset hrows i pr)
                (recur p))
              (do
                (aset hvals i v)
                (aset hrows i r))))
          (do
            (aset hvals 0 v)
            (aset hrows 0 r))))
      (inc sz))
    (do
      (when (topk-double-worse? desc (aget hvals 0) (aget hrows 0) v r)
        (topk-double-sift-down! desc cap hvals hrows v r))
      sz)))

(defn- topk-double-native!
  [^long n ^doubles data ^longs null-bits ^long has-nulls
   ^doubles zm-min ^doubles zm-max ^longs zm-cnt ^longs zm-has-nan
   ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices
   ^long cap ^long desc ^longs out-rows]
  (native [^long n ^doubles data ^longs null-bits ^long has-nulls
           ^doubles zm-min ^doubles zm-max ^longs zm-cnt ^longs zm-has-nan
           ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices
           ^long cap ^long desc ^longs out-rows]
    (if (<= cap 0)
      0
      (let [hvals (double-array cap)
            hrows (long-array cap)
            n-chunks (quot (+ n 1023) 1024)
            hsize
            (loop [c 0 sz 0]
              (if (< c n-chunks)
                (let [fl (if (zero? use-sel) 1 (aget seg-flags c))]
                  (if (or (zero? fl) (zero? (aget zm-cnt c)))
                    (recur (inc c) sz)
                    (let [skip? (if (and (= sz cap) (zero? (aget zm-has-nan c)))
                                  (let [bound (aget hvals 0)]
                                    (if (not (= bound bound))
                                      false
                                      (if (zero? desc)
                                        (> (aget zm-min c) bound)
                                        (< (aget zm-max c) bound))))
                                  false)]
                      (if skip?
                        (recur (inc c) sz)
                        (if (= fl 1)
                          (let [start (bit-shift-left c 10)
                                end-raw (+ start 1024)
                                end (if (< end-raw n) end-raw n)
                                nsz (loop [i start s sz]
                                      (if (< i end)
                                        (if (valid-row? null-bits has-nulls i)
                                          (recur (inc i) (topk-double-push! desc cap s hvals hrows (aget data i) i))
                                          (recur (inc i) s))
                                        s))]
                            (recur (inc c) nsz))
                          (let [st (aget seg-offs c)
                                en (aget seg-offs (inc c))
                                nsz (loop [k st s sz]
                                      (if (< k en)
                                        (let [idx (aget indices k)]
                                          (if (valid-row? null-bits has-nulls idx)
                                            (recur (inc k) (topk-double-push! desc cap s hvals hrows (aget data idx) idx))
                                            (recur (inc k) s)))
                                        s))]
                            (recur (inc c) nsz)))))))
                sz))]
        (loop [rem hsize]
          (when (pos? rem)
            (let [r1 (dec rem)]
              (aset out-rows r1 (aget hrows 0))
              (when (pos? r1)
                (topk-double-sift-down! desc r1 hvals hrows (aget hvals r1) (aget hrows r1)))
              (recur r1))))
        hsize))))

;; ---------------------------------------------------------------------------
;; Native open-addressing hash join with bloom bitset prefilter (two-pass)

(defn- hash-join-build-and-count-native!
  "Build open-addressing chained hash table on `bkeys` (0..nb-1) + bloom bitset,
   then count total equi-join matches against `pkeys` (0..np-1).
   Null keys (per validity bitset) never match."
  [^long nb ^longs bkeys ^longs b-nb ^long b-hn
   ^long np ^longs pkeys ^longs p-nb ^long p-hn
   ^long cap ^longs ht-head ^longs ht-next ^longs bloom]
  (native [^long nb ^longs bkeys ^longs b-nb ^long b-hn
           ^long np ^longs pkeys ^longs p-nb ^long p-hn
           ^long cap ^longs ht-head ^longs ht-next ^longs bloom]
    (let [mask (dec cap)
          bmask (dec (bit-shift-left cap 2))]
      ;; Init heads to -1
      (loop [i 0]
        (when (< i cap)
          (aset ht-head i -1)
          (recur (inc i))))
      ;; Build chained hash table + bloom bitset (32 bits/word)
      (loop [i 0]
        (when (< i nb)
          (if (valid-row? b-nb b-hn i)
            (let [k (aget bkeys i)
                  h (hash-i64 k)
                  slot (bit-and h mask)
                  bbit (bit-and (bit-xor h (bit-shift-right h 11)) bmask)
                  bw (bit-shift-right bbit 5)]
              (aset bloom bw (bit-or (aget bloom bw) (bit-shift-left 1 (bit-and bbit 31))))
              (aset ht-next i (aget ht-head slot))
              (aset ht-head slot i))
            (aset ht-next i -1))
          (recur (inc i))))
      ;; Probe count pass
      (loop [j 0 total 0]
        (if (< j np)
          (if (valid-row? p-nb p-hn j)
            (let [k (aget pkeys j)
                  h (hash-i64 k)
                  bbit (bit-and (bit-xor h (bit-shift-right h 11)) bmask)
                  bw (bit-shift-right bbit 5)]
              (if (zero? (bit-and (aget bloom bw) (bit-shift-left 1 (bit-and bbit 31))))
                (recur (inc j) total)
                (let [slot (bit-and h mask)
                      mc (loop [cur (aget ht-head slot) acc 0]
                           (if (>= cur 0)
                             (recur (aget ht-next cur)
                                    (if (= (aget bkeys cur) k) (inc acc) acc))
                             acc))]
                  (recur (inc j) (+ total mc)))))
            (recur (inc j) total))
          total)))))

(defn- hash-join-fill-native!
  "Fill matched (build-idx, probe-idx) pairs into out-b and out-p."
  [^longs bkeys ^long np ^longs pkeys ^longs p-nb ^long p-hn
   ^long cap ^longs ht-head ^longs ht-next ^longs bloom
   ^longs out-b ^longs out-p]
  (native [^longs bkeys ^long np ^longs pkeys ^longs p-nb ^long p-hn
           ^long cap ^longs ht-head ^longs ht-next ^longs bloom
           ^longs out-b ^longs out-p]
    (let [mask (dec cap)
          bmask (dec (bit-shift-left cap 2))]
      (loop [j 0 pos 0]
        (if (< j np)
          (if (valid-row? p-nb p-hn j)
            (let [k (aget pkeys j)
                  h (hash-i64 k)
                  bbit (bit-and (bit-xor h (bit-shift-right h 11)) bmask)
                  bw (bit-shift-right bbit 5)]
              (if (zero? (bit-and (aget bloom bw) (bit-shift-left 1 (bit-and bbit 31))))
                (recur (inc j) pos)
                (let [slot (bit-and h mask)
                      npos (loop [cur (aget ht-head slot) p pos]
                             (if (>= cur 0)
                               (if (= (aget bkeys cur) k)
                                 (do
                                   (aset out-b p cur)
                                   (aset out-p p j)
                                   (recur (aget ht-next cur) (inc p)))
                                 (recur (aget ht-next cur) p))
                               p))]
                  (recur (inc j) npos))))
            (recur (inc j) pos))
          pos)))))

;; ---------------------------------------------------------------------------
;; HyperLogLog (count-distinct-approx) & stack-64-slot exact count-distinct

(defn- hll-count-distinct-long-native
  "HyperLogLog (p=12, m=4096 registers) cardinality estimate over a :int or
   :dict code column with optional rowsel. Standard error ~1.6%."
  [^long n ^longs data ^longs null-bits ^long has-nulls
   ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices]
  (native [^long n ^longs data ^longs null-bits ^long has-nulls
           ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices]
    (let [regs (long-array 4096)
          n-chunks (quot (+ n 1023) 1024)]
      ;; Feed all valid selected rows into HLL registers
      (loop [c 0]
        (when (< c n-chunks)
          (let [fl (if (zero? use-sel) 1 (aget seg-flags c))]
            (when (not (zero? fl))
              (if (= fl 1)
                (let [start (bit-shift-left c 10)
                      end-raw (+ start 1024)
                      end (if (< end-raw n) end-raw n)]
                  (loop [i start]
                    (when (< i end)
                      (when (valid-row? null-bits has-nulls i)
                        (let [v (aget data i)
                              h1 (hash-i64 v)
                              h2 (hash-i64-2 v)
                              reg (bit-and h1 4095)
                              rem1 (bit-and (unsigned-bit-shift-right h1 12) 262143)
                              ;; 18 bits from h1 + 30 bits from h2 = 48 bits
                              rho (if (zero? rem1)
                                    (+ 19 (clz-30 (bit-and h2 1073741823)))
                                    (inc (clz-30 (bit-shift-left rem1 12))))]
                          (when (> rho (aget regs reg))
                            (aset regs reg rho))))
                      (recur (inc i)))))
                (let [st (aget seg-offs c)
                      en (aget seg-offs (inc c))]
                  (loop [k st]
                    (when (< k en)
                      (let [idx (aget indices k)]
                        (when (valid-row? null-bits has-nulls idx)
                          (let [v (aget data idx)
                                h1 (hash-i64 v)
                                h2 (hash-i64-2 v)
                                reg (bit-and h1 4095)
                                rem1 (bit-and (unsigned-bit-shift-right h1 12) 262143)
                                rho (if (zero? rem1)
                                      (+ 19 (clz-30 (bit-and h2 1073741823)))
                                      (inc (clz-30 (bit-shift-left rem1 12))))]
                            (when (> rho (aget regs reg))
                              (aset regs reg rho)))))
                      (recur (inc k))))))))
          (recur (inc c))))
      ;; Harmonic mean + small-range LinearCounting bias correction
      (loop [r 0 inv-sum 0.0 zeros 0]
        (if (< r 4096)
          (let [rv (aget regs r)]
            (if (zero? rv)
              (recur (inc r) (+ inv-sum 1.0) (inc zeros))
              (recur (inc r) (+ inv-sum (Math/pow 2.0 (double (- rv)))) zeros)))
          (let [m 4096.0
                alpha-mm (/ (* 0.7213 m m) (+ 1.0 (/ 1.079 m)))
                est (/ alpha-mm inv-sum)]
            (if (and (<= est (* 2.5 m)) (pos? zeros))
              (long (+ 0.5 (* m (Math/log (/ m (double zeros))))))
              (long (+ 0.5 est)))))))))

(defn- count-distinct-dict-native
  "Exact distinct count over a dictionary-coded column using a 32-bit/word bitset."
  [^long n ^longs codes ^longs null-bits ^long has-nulls ^long card
   ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices]
  (native [^long n ^longs codes ^longs null-bits ^long has-nulls ^long card
           ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices]
    (let [words (quot (+ card 31) 32)
          seen (long-array (if (pos? words) words 1))
          n-chunks (quot (+ n 1023) 1024)]
      (loop [c 0 total 0]
        (if (< c n-chunks)
          (let [fl (if (zero? use-sel) 1 (aget seg-flags c))]
            (if (zero? fl)
              (recur (inc c) total)
              (if (= fl 1)
                (let [start (bit-shift-left c 10)
                      end-raw (+ start 1024)
                      end (if (< end-raw n) end-raw n)
                      nt (loop [i start t total]
                           (if (< i end)
                             (if (valid-row? null-bits has-nulls i)
                               (let [code (aget codes i)
                                     w (bit-shift-right code 5)
                                     bit (bit-shift-left 1 (bit-and code 31))
                                     old (aget seen w)]
                                 (if (zero? (bit-and old bit))
                                   (do (aset seen w (bit-or old bit)) (recur (inc i) (inc t)))
                                   (recur (inc i) t)))
                               (recur (inc i) t))
                             t))]
                  (recur (inc c) nt))
                (let [st (aget seg-offs c)
                      en (aget seg-offs (inc c))
                      nt (loop [k st t total]
                           (if (< k en)
                             (let [idx (aget indices k)]
                               (if (valid-row? null-bits has-nulls idx)
                                 (let [code (aget codes idx)
                                       w (bit-shift-right code 5)
                                       bit (bit-shift-left 1 (bit-and code 31))
                                       old (aget seen w)]
                                   (if (zero? (bit-and old bit))
                                     (do (aset seen w (bit-or old bit)) (recur (inc k) (inc t)))
                                     (recur (inc k) t)))
                                 (recur (inc k) t)))
                             t))]
                  (recur (inc c) nt)))))
          total)))))

(defn- count-distinct-long-native
  "Exact distinct count over a :int column using a stack-allocated 64-slot
   recent-value cache (Rayforce cdfuse) in front of an open-addressing hash set."
  [^long n ^longs data ^longs null-bits ^long has-nulls ^long cap
   ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices]
  (native [^long n ^longs data ^longs null-bits ^long has-nulls ^long cap
           ^long use-sel ^longs seg-flags ^longs seg-offs ^longs indices]
    (let [;; Stack-allocated 64-slot recent-value filter (<= 256 -> C stack!)
          cache-v (long-array 64)
          cache-ok (long-array 64)
          ht-keys (long-array cap)
          ht-used (long-array cap)
          mask (dec cap)
          n-chunks (quot (+ n 1023) 1024)]
      (loop [c 0 total 0]
        (if (< c n-chunks)
          (let [fl (if (zero? use-sel) 1 (aget seg-flags c))]
            (if (zero? fl)
              (recur (inc c) total)
              (if (= fl 1)
                (let [start (bit-shift-left c 10)
                      end-raw (+ start 1024)
                      end (if (< end-raw n) end-raw n)
                      nt (loop [i start t total]
                           (if (< i end)
                             (if (valid-row? null-bits has-nulls i)
                               (let [v (aget data i)
                                     h (hash-i64 v)
                                     cslot (bit-and h 63)]
                                 (if (and (= 1 (aget cache-ok cslot)) (= v (aget cache-v cslot)))
                                   (recur (inc i) t)
                                   (do
                                     (aset cache-ok cslot 1)
                                     (aset cache-v cslot v)
                                     (let [added
                                           (loop [s (bit-and h mask)]
                                             (if (zero? (aget ht-used s))
                                               (do (aset ht-used s 1)
                                                   (aset ht-keys s v)
                                                   1)
                                               (if (= (aget ht-keys s) v)
                                                 0
                                                 (recur (bit-and (inc s) mask)))))]
                                       (recur (inc i) (+ t added))))))
                               (recur (inc i) t))
                             t))]
                  (recur (inc c) nt))
                (let [st (aget seg-offs c)
                      en (aget seg-offs (inc c))
                      nt (loop [k st t total]
                           (if (< k en)
                             (let [idx (aget indices k)]
                               (if (valid-row? null-bits has-nulls idx)
                                 (let [v (aget data idx)
                                       h (hash-i64 v)
                                       cslot (bit-and h 63)]
                                   (if (and (= 1 (aget cache-ok cslot)) (= v (aget cache-v cslot)))
                                     (recur (inc k) t)
                                     (do
                                       (aset cache-ok cslot 1)
                                       (aset cache-v cslot v)
                                       (let [added
                                             (loop [s (bit-and h mask)]
                                               (if (zero? (aget ht-used s))
                                                 (do (aset ht-used s 1)
                                                     (aset ht-keys s v)
                                                     1)
                                                 (if (= (aget ht-keys s) v)
                                                   0
                                                   (recur (bit-and (inc s) mask)))))]
                                         (recur (inc k) (+ t added))))))
                                 (recur (inc k) t)))
                             t))]
                  (recur (inc c) nt)))))
          total)))))

;; ---------------------------------------------------------------------------
;; Columnar mirror construction & immutable table-set identity cache

(defn- next-pow2 ^long [^long n]
  (loop [p 16]
    (if (>= p n) p (recur (bit-shift-left p 1)))))

(defn- set-valid-bit! [^longs bits ^long i]
  (let [w (bit-shift-right i 5)
        b (bit-and i 31)]
    (aset bits w (bit-or (aget bits w) (bit-shift-left 1 b)))))

(defn- infer-col-kind [rows col]
  (loop [i 0 n (count rows) seen nil]
    (if (< i n)
      (let [v (get (nth rows i) col)]
        (if (nil? v)
          (recur (unchecked-inc i) n seen)
          (let [k (cond
                    (integer? v) (if (and (>= v FIXNUM-MIN) (<= v FIXNUM-MAX)) :int :obj)
                    (float? v) :real
                    (boolean? v) :bool
                    (or (keyword? v) (string? v)) :dict
                    :else :obj)]
            (cond
              (nil? seen) (recur (unchecked-inc i) n k)
              (= seen k) (recur (unchecked-inc i) n seen)
              (and (= seen :int) (= k :real)) (recur (unchecked-inc i) n :real)
              (and (= seen :real) (= k :int)) (recur (unchecked-inc i) n :real)
              :else :obj))))
      (or seen :obj))))

(defn- ddl-kind->col-kind [ddl-kind]
  (case ddl-kind
    :int :int
    :real :real
    :bool :bool
    (:keyword :text :varchar) :dict
    :obj))

(defn- build-int-column [col rows]
  (let [n (count rows)
        n-chunks (long (quot (+ n 1023) 1024))
        arr (long-array n)
        words (long (max 1 (quot (+ n 31) 32)))
        nb (long-array words)
        has-nulls (volatile! false)
        overflow-fixnum (volatile! false)]
    (dotimes [i n]
      (let [v (get (nth rows i) col)]
        (if (nil? v)
          (vreset! has-nulls true)
          (if (and (integer? v) (>= v FIXNUM-MIN) (<= v FIXNUM-MAX))
            (do (aset arr i (long v))
                (set-valid-bit! nb i))
            (vreset! overflow-fixnum true)))))
    (if @overflow-fixnum
      ;; Fallback to generic :obj column for BigInt / mixed values
      (let [objs (object-array n)]
        (dotimes [i n] (aset objs i (get (nth rows i) col)))
        {:name col :kind :obj :n n :n-chunks n-chunks :data objs :has-nulls? @has-nulls})
      (let [hn? @has-nulls
            nb-arg (if hn? nb dummy-longs)
            hn-flag (if hn? 1 0)
            zm-min (long-array (max 1 n-chunks))
            zm-max (long-array (max 1 n-chunks))
            zm-sum (long-array (max 1 n-chunks))
            zm-cnt (long-array (max 1 n-chunks))
            sum-ok? (if (pos? n)
                      (try
                        (build-int-zonemaps-native! n arr nb-arg hn-flag zm-min zm-max zm-sum zm-cnt 1)
                        true
                        (catch Exception _
                          (build-int-zonemaps-native! n arr nb-arg hn-flag zm-min zm-max zm-sum zm-cnt 0)
                          false))
                      true)]
        {:name col :kind :int :n n :n-chunks n-chunks
         :data arr :null-bits nb-arg :has-nulls? hn?
         :zm-min zm-min :zm-max zm-max :zm-sum zm-sum :zm-cnt zm-cnt
         :zm-sum-ok? sum-ok?}))))

(defn- build-real-column [col rows]
  (let [n (count rows)
        n-chunks (long (quot (+ n 1023) 1024))
        arr (double-array n)
        words (long (max 1 (quot (+ n 31) 32)))
        nb (long-array words)
        has-nulls (volatile! false)]
    (dotimes [i n]
      (let [v (get (nth rows i) col)]
        (if (nil? v)
          (vreset! has-nulls true)
          (do (aset arr i (double v))
              (set-valid-bit! nb i)))))
    (let [hn? @has-nulls
          nb-arg (if hn? nb dummy-longs)
          hn-flag (if hn? 1 0)
          zm-min (double-array (max 1 n-chunks))
          zm-max (double-array (max 1 n-chunks))
          zm-sum (double-array (max 1 n-chunks))
          zm-cnt (long-array (max 1 n-chunks))
          zm-has-nan (long-array (max 1 n-chunks))]
      (when (pos? n)
        (build-real-zonemaps-native! n arr nb-arg hn-flag zm-min zm-max zm-sum zm-cnt zm-has-nan))
      {:name col :kind :real :n n :n-chunks n-chunks
       :data arr :null-bits nb-arg :has-nulls? hn?
       :zm-min zm-min :zm-max zm-max :zm-sum zm-sum :zm-cnt zm-cnt
       :zm-has-nan zm-has-nan})))

(defn- build-bool-column [col rows]
  (let [n (count rows)
        n-chunks (long (quot (+ n 1023) 1024))
        arr (long-array n)
        words (long (max 1 (quot (+ n 31) 32)))
        nb (long-array words)
        has-nulls (volatile! false)
        seen (volatile! 0)]
    (dotimes [i n]
      (let [v (get (nth rows i) col)]
        (if (nil? v)
          (do (aset arr i -1) (vreset! has-nulls true))
          (do (aset arr i (if v 1 0))
              (vswap! seen bit-or (if v 2 1))
              (set-valid-bit! nb i)))))
    (let [s (long @seen)
          distinct-count (+ (bit-and s 1) (unsigned-bit-shift-right s 1))
          hn? @has-nulls
          nb-arg (if hn? nb dummy-longs)
          hn-flag (if hn? 1 0)
          zm-min (long-array (max 1 n-chunks))
          zm-max (long-array (max 1 n-chunks))
          zm-sum (long-array (max 1 n-chunks))
          zm-cnt (long-array (max 1 n-chunks))]
      (when (pos? n)
        (build-int-zonemaps-native! n arr nb-arg hn-flag zm-min zm-max zm-sum zm-cnt 0))
      {:name col :kind :bool :n n :n-chunks n-chunks
       :data arr :null-bits nb-arg :has-nulls? hn?
       :zm-min zm-min :zm-max zm-max :zm-cnt zm-cnt
       :val->code {false 0 true 1} :code->val [false true] :card 2
       :distinct-count distinct-count})))

(defn- build-dict-column [col rows]
  (let [n (count rows)
        n-chunks (long (quot (+ n 1023) 1024))
        codes (long-array n)
        words (long (max 1 (quot (+ n 31) 32)))
        nb (long-array words)
        has-nulls (volatile! false)
        v2c (volatile! (transient {}))
        c2v (volatile! (transient []))
        next-code (volatile! 0)]
    (dotimes [i n]
      (let [v (get (nth rows i) col)]
        (if (nil? v)
          (do (aset codes i -1) (vreset! has-nulls true))
          (let [existing (get @v2c v)
                code (if (some? existing)
                       (long existing)
                       (let [c (long @next-code)]
                         (vreset! next-code (unchecked-inc c))
                         (vreset! v2c (assoc! @v2c v c))
                         (vreset! c2v (conj! @c2v v))
                         c))]
            (aset codes i code)
            (set-valid-bit! nb i)))))
    (let [val->code (persistent! @v2c)
          code->val (persistent! @c2v)
          card (long @next-code)
          hn? @has-nulls
          nb-arg (if hn? nb dummy-longs)
          hn-flag (if hn? 1 0)
          zm-min (long-array (max 1 n-chunks))
          zm-max (long-array (max 1 n-chunks))
          zm-sum (long-array (max 1 n-chunks))
          zm-cnt (long-array (max 1 n-chunks))]
      (when (pos? n)
        (build-int-zonemaps-native! n codes nb-arg hn-flag zm-min zm-max zm-sum zm-cnt 0))
      {:name col :kind :dict :n n :n-chunks n-chunks
       :codes codes :data codes :null-bits nb-arg :has-nulls? hn?
       :val->code val->code :code->val code->val :card card
       :zm-min zm-min :zm-max zm-max :zm-cnt zm-cnt})))

(defn- build-obj-column [col rows]
  (let [n (count rows)
        n-chunks (long (quot (+ n 1023) 1024))
        objs (object-array n)
        has-nulls (volatile! false)]
    (dotimes [i n]
      (let [v (get (nth rows i) col)]
        (when (nil? v) (vreset! has-nulls true))
        (aset objs i v)))
    {:name col :kind :obj :n n :n-chunks n-chunks
     :data objs :has-nulls? @has-nulls}))

(defn columnize-rows
  "Build a columnar table directly from a collection of row maps.
   `col-types` is an optional map of `{col-kw kind}` where kind is one of
   `:int`, `:real`, `:bool`, `:dict`, `:obj` (missing columns are inferred)."
  ([rows] (columnize-rows rows nil))
  ([rows col-types]
   (let [row-vec (if (vector? rows) rows (vec rows))
         n (count row-vec)
         n-chunks (long (quot (+ n 1023) 1024))
         col-names (let [ks (transient (if (seq col-types) (set (keys col-types)) #{}))]
                     (dotimes [i n]
                       (doseq [k (keys (nth row-vec i))]
                         (conj! ks k)))
                     (vec (persistent! ks)))
         cols (reduce (fn [m col]
                        (let [kind (or (get col-types col)
                                       (infer-col-kind row-vec col))
                              cdesc (case kind
                                      :int (build-int-column col row-vec)
                                      :real (build-real-column col row-vec)
                                      :bool (build-bool-column col row-vec)
                                      :dict (build-dict-column col row-vec)
                                      (build-obj-column col row-vec))]
                          (assoc m col cdesc)))
                      {}
                      col-names)]
     {:n n
      :n-chunks n-chunks
      :chunk-size CHUNK-SIZE
      :rows row-vec
      :columns cols})))

(defonce ^:private columnize-cache (atom {}))
(def ^:private COLUMNIZE-CACHE-MAX 64)

(defn columnize
  "Build or retrieve a cached columnar snapshot of `table-name` from Relatum `db`.
   Cached by immutable table-set identity (`identical?`), so repeated queries on
   the same db snapshot hit the cache in O(1) while any transaction automatically
   invalidates the entry. Uses DDL column types from `relatum.schema` when the
   table is registered, inferring types otherwise.
   Optional `opts`: `{:sort-by col-kw}` clusters rows by `col-kw` so chunk zone
   maps achieve maximum chunk skipping and Top-K pruning."
  ([db table-name] (columnize db table-name nil))
  ([db table-name opts]
   (let [sort-col (:sort-by opts)
         cache-key [table-name sort-col]
         table-set (get db table-name)
         tschema (schema/table table-name)
         cached (get @columnize-cache cache-key)]
     (if (and cached
              (identical? (:source cached) table-set)
              (= (:schema cached) tschema))
       (:table cached)
       (let [col-types (when tschema
                         (into {}
                               (map (fn [c] [(:name c) (ddl-kind->col-kind (get-in c [:type :kind]))]))
                               (:columns tschema)))
             rows (if sort-col
                    (vec (sort-by sort-col (or table-set [])))
                    (or table-set []))
             ct (assoc (columnize-rows rows col-types) :table table-name)]
         (swap! columnize-cache
                (fn [m]
                  (let [m (if (and (>= (count m) COLUMNIZE-CACHE-MAX)
                                   (not (contains? m cache-key)))
                            (dissoc m (first (keys m)))
                            m)]
                    (assoc m cache-key {:source table-set :schema tschema :table ct}))))
         ct)))))

(defn clear-cache!
  "Clear the cached columnar mirrors."
  []
  (reset! columnize-cache {})
  nil)

;; ---------------------------------------------------------------------------
;; Optional (jolt.native/jit?)-gated native-fn fused expression compiler

(defonce ^:private jit-expr-cache (atom {}))
(def ^:private MAX-JIT-SHAPES 128)

(def ^:private jit-arith-ops
  {+ '+ - '- * '* / '/ quot 'quot rem 'rem})

(def ^:private jit-cmp-ops
  {= '= not= 'not= < '< <= '<= > '> >= '>=})

(defn- analyze-jit-expr
  "Attempt to translate a compound numeric :where expression into a shape AST
   over non-null :int/:real columns, extracting scalar constants into `params`.
   Returns `{:ast form :cols {kw {:sym s :kind k}} :params [[sym kind val] ...]}`
   or nil if the expression cannot be JIT-fused."
  [ct expr]
  (let [cols-used (volatile! {})
        params (volatile! [])
        col-sym! (fn [kw]
                   (let [c (get (:columns ct) kw)]
                     (when (and c (or (= :int (:kind c)) (= :real (:kind c))))
                       (if-some [info (get @cols-used kw)]
                         (:sym info)
                         (let [idx (count @cols-used)
                               s (symbol (str "col_" idx))
                               k (:kind c)]
                           (vswap! cols-used assoc kw {:sym s :kind k :idx idx :col kw})
                           s)))))
        param-sym! (fn [v]
                     (let [idx (count @params)
                           k (if (integer? v) :int :real)
                           s (symbol (str "p_" idx))
                           val (if (= k :int) (long v) (double v))]
                       (vswap! params conj [s k val])
                       [s k]))
        ok? (volatile! true)]
    (letfn [(compile-num [x]
              (cond
                (keyword? x)
                (if-some [s (col-sym! x)]
                  (let [k (:kind (get @cols-used x))]
                    [(list 'aget s 'i) k])
                  (do (vreset! ok? false) nil))

                (integer? x)
                (if (or (< x FIXNUM-MIN) (> x FIXNUM-MAX))
                  (do (vreset! ok? false) nil)
                  (param-sym! x))

                (float? x)
                (param-sym! x)

                (and (vector? x) (= 3 (count x)))
                (if-some [op-sym (get jit-arith-ops (nth x 0))]
                  (let [[a ka] (compile-num (nth x 1))
                        [b kb] (compile-num (nth x 2))]
                    (when @ok?
                      (if (= op-sym '/)
                        (if (and (= ka :int) (= kb :int))
                          (do (vreset! ok? false) nil)
                          [(list '/ (list 'double a) (list 'double b)) :real])
                        (if (or (= op-sym 'quot) (= op-sym 'rem))
                          (if (and (= ka :int) (= kb :int))
                            [(list op-sym a b) :int]
                            (do (vreset! ok? false) nil))
                          (let [rk (if (or (= ka :real) (= kb :real)) :real :int)
                                a' (if (and (= rk :real) (= ka :int)) (list 'double a) a)
                                b' (if (and (= rk :real) (= kb :int)) (list 'double b) b)]
                            [(list op-sym a' b') rk])))))
                  (do (vreset! ok? false) nil))

                :else
                (do (vreset! ok? false) nil)))

            (compile-bool [x]
              (cond
                (and (vector? x) (seq x))
                (let [op (nth x 0)]
                  (cond
                    (= :and op)
                    (let [subs (mapv compile-bool (subvec x 1))]
                      (when @ok? (cons 'and subs)))

                    (= :or op)
                    (let [subs (mapv compile-bool (subvec x 1))]
                      (when @ok? (cons 'or subs)))

                    (and (= :not op) (= 2 (count x)))
                    (let [sub (compile-bool (nth x 1))]
                      (when @ok? (list 'not sub)))

                    (and (= 3 (count x)) (contains? jit-cmp-ops op))
                    (let [op-sym (get jit-cmp-ops op)
                          [a ka] (compile-num (nth x 1))
                          [b kb] (compile-num (nth x 2))]
                      (when @ok?
                        (if (and (or (= op-sym '=) (= op-sym 'not=)) (not= ka kb))
                          (do (vreset! ok? false) nil)
                          (let [rk (if (or (= ka :real) (= kb :real)) :real :int)
                                a' (if (and (= rk :real) (= ka :int)) (list 'double a) a)
                                b' (if (and (= rk :real) (= kb :int)) (list 'double b) b)]
                            (list op-sym a' b')))))

                    :else
                    (do (vreset! ok? false) nil)))
                :else
                (do (vreset! ok? false) nil)))]
      (let [ast (compile-bool expr)
            cu @cols-used]
        (when (and @ok? ast (seq cu)
                   ;; Only JIT-fuse when referenced columns have no nulls (fast path)
                   (every? #(not (:has-nulls? (get (:columns ct) %))) (keys cu)))
          {:ast ast
           :cols (vec (sort-by :idx (vals cu)))
           :params @params})))))

(defn- build-jit-morsel-fn [cols-meta params-meta ast]
  (let [col-params (mapv (fn [{:keys [sym kind]}]
                           (with-meta sym {:tag (if (= kind :int) 'longs 'doubles)}))
                         cols-meta)
        val-params (mapv (fn [[sym kind _]]
                           (with-meta sym {:tag (if (= kind :int) 'long 'double)}))
                         params-meta)
        arg-vec (into [(with-meta 'n {:tag 'long})
                       (with-meta 'seg_flags {:tag 'longs})
                       (with-meta 'seg_offs {:tag 'longs})
                       (with-meta 'indices {:tag 'longs})]
                      (concat col-params val-params))
        body `((let [n-chunks# (quot (+ ~'n 1023) 1024)]
                 (loop [c# 0 out-pos# 0 total# 0]
                   (if (< c# n-chunks#)
                     (let [start# (bit-shift-left c# 10)
                           end-raw# (+ start# 1024)
                           end# (if (< end-raw# ~'n) end-raw# ~'n)
                           clen# (- end# start#)]
                       (aset ~'seg_offs c# out-pos#)
                       (let [new-pos# (loop [~'i start# pos# out-pos#]
                                        (if (< ~'i end#)
                                          (if ~ast
                                            (do (aset ~'indices pos# ~'i)
                                                (recur (inc ~'i) (inc pos#)))
                                            (recur (inc ~'i) pos#))
                                          pos#))
                             matched# (- new-pos# out-pos#)]
                         (if (zero? matched#)
                           (do (aset ~'seg_flags c# 0) (recur (inc c#) out-pos# total#))
                           (if (= matched# clen#)
                             (do (aset ~'seg_flags c# 1) (recur (inc c#) out-pos# (+ total# clen#)))
                             (do (aset ~'seg_flags c# 2) (recur (inc c#) new-pos# (+ total# matched#)))))))
                     (do
                       (aset ~'seg_offs n-chunks# out-pos#)
                       total#)))))]
    (jn/native-fn arg-vec body (the-ns 'relatum.columnar))))

(defn- try-jit-fused-filter
  "Compile and run a compound numeric predicate via shape-cached `native-fn`
   when `(jolt.native/jit?)` is true. Returns a rowsel map or nil."
  [ct expr]
  (when (jn/jit?)
    (when-some [{:keys [ast cols params]} (analyze-jit-expr ct expr)]
      (let [shape-key [(mapv :kind cols) (mapv second params) ast]
            kfn (or (get @jit-expr-cache shape-key)
                    (when (< (count @jit-expr-cache) MAX-JIT-SHAPES)
                      (try
                        (let [f (build-jit-morsel-fn cols params ast)]
                          (swap! jit-expr-cache assoc shape-key f)
                          f)
                        (catch Throwable _ nil))))]
        (when kfn
          (try
            (let [n (long (:n ct))
                  n-chunks (long (:n-chunks ct))
                  seg-flags (long-array (max 1 n-chunks))
                  seg-offs (long-array (inc (max 1 n-chunks)))
                  indices (long-array (max 1 n))
                  col-arrs (mapv #(:data (get (:columns ct) (:col %))) cols)
                  p-vals (mapv #(nth % 2) params)
                  total (long (apply kfn n seg-flags seg-offs indices (concat col-arrs p-vals)))]
              {:n n :n-chunks n-chunks
               :seg-flags seg-flags :seg-offs seg-offs :indices indices
               :count total})
            (catch Throwable _ nil)))))))

;; ---------------------------------------------------------------------------
;; Morsel selection (rowsel) construction & filter API

(defn all-rowsel
  "A rowsel selecting every row in `ct` in O(N/1024)."
  [ct]
  (let [n (long (:n ct))
        n-chunks (long (:n-chunks ct))
        seg-flags (long-array (max 1 n-chunks))
        seg-offs (long-array (inc (max 1 n-chunks)))]
    (dotimes [c n-chunks] (aset seg-flags c SEG-ALL))
    {:n n :n-chunks n-chunks
     :seg-flags seg-flags :seg-offs seg-offs :indices dummy-longs
     :count n}))

(defn empty-rowsel
  "A rowsel selecting 0 rows in `ct`."
  [ct]
  (let [n (long (:n ct))
        n-chunks (long (:n-chunks ct))]
    {:n n :n-chunks n-chunks
     :seg-flags (long-array (max 1 n-chunks))
     :seg-offs (long-array (inc (max 1 n-chunks)))
     :indices dummy-longs
     :count 0}))

(def ^:private op->code
  {= OP-EQ not= OP-NE < OP-LT <= OP-LE > OP-GT >= OP-GE})

(def ^:private flip-op
  {OP-EQ OP-EQ OP-NE OP-NE OP-LT OP-GT OP-LE OP-GE OP-GT OP-LT OP-GE OP-LE})

(defn- build-rowsel-from-pred
  "Build a rowsel from a Clojure row predicate (fallback for :obj or arbitrary fns).
   When `in-sel` is non-nil, only evaluates `pred` on rows selected by `in-sel`
   (skipping SEG-NONE chunks and scanning only `in-indices` on SEG-MIX chunks)."
  ([ct pred] (build-rowsel-from-pred ct nil pred))
  ([ct in-sel pred]
   (if (and in-sel (zero? (long (:count in-sel))))
     (empty-rowsel ct)
     (let [n (long (:n ct))
           rows (:rows ct)
           n-chunks (long (:n-chunks ct))
           seg-flags (long-array (max 1 n-chunks))
           seg-offs (long-array (inc (max 1 n-chunks)))
           indices (long-array (max 1 n))
           in-sf ^longs (when in-sel (:seg-flags in-sel))
           in-so ^longs (when in-sel (:seg-offs in-sel))
           in-idx ^longs (when in-sel (:indices in-sel))]
       (loop [c 0 out-pos 0 total 0]
         (if (< c n-chunks)
           (let [start (bit-shift-left c 10)
                 end (min (+ start 1024) n)
                 clen (- end start)
                 fl (if in-sel (aget in-sf c) SEG-ALL)]
             (aset seg-offs c out-pos)
             (cond
               (= fl SEG-NONE)
               (do (aset seg-flags c SEG-NONE)
                   (recur (unchecked-inc c) out-pos total))

               (= fl SEG-ALL)
               (let [np (loop [i start p out-pos]
                          (if (< i end)
                            (if (pred (nth rows i))
                              (do (aset indices p i) (recur (unchecked-inc i) (unchecked-inc p)))
                              (recur (unchecked-inc i) p))
                            p))
                     matched (- np out-pos)]
                 (cond
                   (zero? matched) (do (aset seg-flags c SEG-NONE) (recur (unchecked-inc c) out-pos total))
                   (= matched clen) (do (aset seg-flags c SEG-ALL) (recur (unchecked-inc c) out-pos (+ total clen)))
                   :else (do (aset seg-flags c SEG-MIX) (recur (unchecked-inc c) np (+ total matched)))))

               :else
               (let [s (aget in-so c)
                     e (aget in-so (unchecked-inc c))
                     np (loop [k s p out-pos]
                          (if (< k e)
                            (let [i (aget in-idx k)]
                              (if (pred (nth rows i))
                                (do (aset indices p i) (recur (unchecked-inc k) (unchecked-inc p)))
                                (recur (unchecked-inc k) p)))
                            p))
                     matched (- np out-pos)]
                 (cond
                   (zero? matched) (do (aset seg-flags c SEG-NONE) (recur (unchecked-inc c) out-pos total))
                   (= matched clen) (do (aset seg-flags c SEG-ALL) (recur (unchecked-inc c) out-pos (+ total clen)))
                   :else (do (aset seg-flags c SEG-MIX) (recur (unchecked-inc c) np (+ total matched)))))))
           (do
             (aset seg-offs n-chunks out-pos)
             {:n n :n-chunks n-chunks
              :seg-flags seg-flags :seg-offs seg-offs :indices indices
              :count total})))))))

(defn- not-rowsel [ct sel]
  (let [n (long (:n ct))
        n-chunks (long (:n-chunks ct))
        of (long-array (max 1 n-chunks))
        oo (long-array (inc (max 1 n-chunks)))
        oi (long-array (max 1 n))
        tot (rowsel-not-native! n (:seg-flags sel) (:seg-offs sel) (:indices sel) of oo oi)]
    {:n n :n-chunks n-chunks :seg-flags of :seg-offs oo :indices oi :count tot}))

(defn- intersect-rowsel [ct in-sel rs]
  (if in-sel
    (let [n (long (:n ct))
          n-chunks (long (:n-chunks ct))
          of (long-array (max 1 n-chunks))
          oo (long-array (inc (max 1 n-chunks)))
          oi (long-array (max 1 n))
          tot (rowsel-and-native! n
                                  (:seg-flags in-sel) (:seg-offs in-sel) (:indices in-sel)
                                  (:seg-flags rs) (:seg-offs rs) (:indices rs)
                                  of oo oi)]
      {:n n :n-chunks n-chunks :seg-flags of :seg-offs oo :indices oi :count tot})
    rs))

(defn- col-kw? [x]
  (and (keyword? x) (not= :% x)))

(defn- escaped-const? [x]
  (and (vector? x) (= 2 (count x))
       (let [op (nth x 0)]
         (or (= :_ op) (= :relatum.engine/esc op)))))

(defn- cmp-const? [x]
  (or (escaped-const? x)
      (and (not (keyword? x)) (not (vector? x)) (not (fn? x)))))

(defn- unwrap-const [x]
  (if (escaped-const? x) (nth x 1) x))

(defn- fallback-rowsel [ct in-sel e]
  (let [rf (expr/row-fn e)]
    (build-rowsel-from-pred ct in-sel #(boolean (rf %)))))

(defn- filter-simple-cmp
  "Execute `[op col const]` (or flipped `[op const col]`), optionally refining `in-sel`."
  [ct in-sel op-code col-kw rhs]
  (let [n (long (:n ct))
        n-chunks (long (:n-chunks ct))
        col (get (:columns ct) col-kw)]
    (cond
      (zero? n) (empty-rowsel ct)

      ;; Nil comparisons
      (nil? rhs)
      (cond
        (= op-code OP-EQ)
        (if (and col (not (:has-nulls? col)))
          (empty-rowsel ct)
          (intersect-rowsel ct in-sel (build-rowsel-from-pred ct #(nil? (get % col-kw)))))
        (= op-code OP-NE)
        (if (and col (not (:has-nulls? col)))
          (or in-sel (all-rowsel ct))
          (intersect-rowsel ct in-sel (build-rowsel-from-pred ct #(some? (get % col-kw)))))
        :else (empty-rowsel ct))

      (nil? col)
      (if (= op-code OP-NE) (or in-sel (all-rowsel ct)) (empty-rowsel ct))

      (= :int (:kind col))
      (if-not (number? rhs)
        (if (= op-code OP-NE) (or in-sel (all-rowsel ct)) (empty-rowsel ct))
        (if (integer? rhs)
          (cond
            (> rhs FIXNUM-MAX)
            (cond
              (= op-code OP-NE) (or in-sel (all-rowsel ct))
              (or (= op-code OP-LT) (= op-code OP-LE))
              (if (:has-nulls? col)
                (filter-simple-cmp ct in-sel OP-NE col-kw nil)
                (or in-sel (all-rowsel ct)))
              :else (empty-rowsel ct))

            (< rhs FIXNUM-MIN)
            (cond
              (= op-code OP-NE) (or in-sel (all-rowsel ct))
              (or (= op-code OP-GT) (= op-code OP-GE))
              (if (:has-nulls? col)
                (filter-simple-cmp ct in-sel OP-NE col-kw nil)
                (or in-sel (all-rowsel ct)))
              :else (empty-rowsel ct))

            :else
            (let [rv (long rhs)
                  sf (long-array (max 1 n-chunks))
                  so (long-array (inc (max 1 n-chunks)))
                  idx (long-array (max 1 n))
                  hn (if (:has-nulls? col) 1 0)
                  tot (if in-sel
                        (refine-long-morsel-native! op-code n (:data col) (:null-bits col) hn
                                                    (:zm-min col) (:zm-max col) (:zm-cnt col) rv
                                                    (:seg-flags in-sel) (:seg-offs in-sel) (:indices in-sel)
                                                    sf so idx)
                        (filter-long-morsel-native! op-code n (:data col) (:null-bits col) hn
                                                    (:zm-min col) (:zm-max col) (:zm-cnt col) rv
                                                    sf so idx))]
              {:n n :n-chunks n-chunks :seg-flags sf :seg-offs so :indices idx :count tot}))
          ;; Comparing :int column against non-integer float/ratio
          (cond
            (= op-code OP-EQ) (empty-rowsel ct)
            (= op-code OP-NE) (or in-sel (all-rowsel ct))
            :else
            (let [f (case op-code 2 < 3 <= 4 > 5 >=)]
              (build-rowsel-from-pred ct in-sel #(let [v (get % col-kw)] (and (some? v) (f v rhs))))))))

      (= :real (:kind col))
      (if-not (number? rhs)
        (if (= op-code OP-NE) (or in-sel (all-rowsel ct)) (empty-rowsel ct))
        (cond
          (and (not (float? rhs)) (= op-code OP-EQ))
          (empty-rowsel ct)

          (and (not (float? rhs)) (= op-code OP-NE))
          (or in-sel (all-rowsel ct))

          (and (not (float? rhs))
               (or (ratio? rhs) (> rhs EXACT-DOUBLE-INT-MAX) (< rhs EXACT-DOUBLE-INT-MIN)))
          (let [f (case op-code 2 < 3 <= 4 > 5 >=)]
            (build-rowsel-from-pred ct in-sel #(let [v (get % col-kw)] (and (some? v) (f v rhs)))))

          :else
          (let [rv (double rhs)
                sf (long-array (max 1 n-chunks))
                so (long-array (inc (max 1 n-chunks)))
                idx (long-array (max 1 n))
                hn (if (:has-nulls? col) 1 0)
                tot (if in-sel
                      (refine-double-morsel-native! op-code n (:data col) (:null-bits col) hn
                                                    (:zm-min col) (:zm-max col) (:zm-cnt col) (:zm-has-nan col) rv
                                                    (:seg-flags in-sel) (:seg-offs in-sel) (:indices in-sel)
                                                    sf so idx)
                      (filter-double-morsel-native! op-code n (:data col) (:null-bits col) hn
                                                    (:zm-min col) (:zm-max col) (:zm-cnt col) (:zm-has-nan col) rv
                                                    sf so idx))]
            {:n n :n-chunks n-chunks :seg-flags sf :seg-offs so :indices idx :count tot})))

      (or (= :dict (:kind col)) (= :bool (:kind col)))
      (if (or (= op-code OP-EQ) (= op-code OP-NE))
        (let [code (get (:val->code col) rhs)]
          (if (nil? code)
            ;; Value never occurs in column!
            (if (= op-code OP-EQ)
              (empty-rowsel ct)
              (or in-sel (all-rowsel ct)))
            (let [rv (long code)
                  sf (long-array (max 1 n-chunks))
                  so (long-array (inc (max 1 n-chunks)))
                  idx (long-array (max 1 n))
                  hn (if (:has-nulls? col) 1 0)
                  tot (if in-sel
                        (refine-long-morsel-native! op-code n (:data col) (:null-bits col) hn
                                                    (:zm-min col) (:zm-max col) (:zm-cnt col) rv
                                                    (:seg-flags in-sel) (:seg-offs in-sel) (:indices in-sel)
                                                    sf so idx)
                        (filter-long-morsel-native! op-code n (:data col) (:null-bits col) hn
                                                    (:zm-min col) (:zm-max col) (:zm-cnt col) rv
                                                    sf so idx))]
              {:n n :n-chunks n-chunks :seg-flags sf :seg-offs so :indices idx :count tot})))
        ;; Ordered comparison on dict/text (e.g. string < "m") -> match via dict values bitset!
        (let [f (case op-code 2 #(neg? (compare %1 %2)) 3 #(not (pos? (compare %1 %2)))
                      4 #(pos? (compare %1 %2)) 5 #(not (neg? (compare %1 %2))))
              c2v (:code->val col)
              card (long (:card col))
              words (long (max 1 (quot (+ card 31) 32)))
              cbits (long-array words)
              any? (volatile! false)]
          (dotimes [c card]
            (when (f (nth c2v c) rhs)
              (set-valid-bit! cbits c)
              (vreset! any? true)))
          (if-not @any?
            (empty-rowsel ct)
            (let [sf (long-array (max 1 n-chunks))
                  so (long-array (inc (max 1 n-chunks)))
                  idx (long-array (max 1 n))
                  hn (if (:has-nulls? col) 1 0)
                  tot (filter-code-bitset-morsel-native! n (:data col) (:null-bits col) hn
                                                         cbits (dec card) sf so idx)
                  rs {:n n :n-chunks n-chunks :seg-flags sf :seg-offs so :indices idx :count tot}]
              (intersect-rowsel ct in-sel rs)))))

      ;; :obj fallback
      :else
      (let [pred (case op-code
                   0 #(= (get % col-kw) rhs)
                   1 #(not= (get % col-kw) rhs)
                   2 #(let [v (get % col-kw)]
                        (and (some? v) (if (and (number? v) (number? rhs)) (< v rhs) (neg? (compare v rhs)))))
                   3 #(let [v (get % col-kw)]
                        (and (some? v) (if (and (number? v) (number? rhs)) (<= v rhs) (not (pos? (compare v rhs))))))
                   4 #(let [v (get % col-kw)]
                        (and (some? v) (if (and (number? v) (number? rhs)) (> v rhs) (pos? (compare v rhs)))))
                   5 #(let [v (get % col-kw)]
                        (and (some? v) (if (and (number? v) (number? rhs)) (>= v rhs) (not (neg? (compare v rhs)))))))]
        (build-rowsel-from-pred ct in-sel pred)))))

(defn- filter-contains-set [ct in-sel val-set col-kw]
  (let [n (long (:n ct))
        n-chunks (long (:n-chunks ct))
        col (get (:columns ct) col-kw)]
    (cond
      (or (zero? n) (empty? val-set)) (empty-rowsel ct)

      (and col (or (= :dict (:kind col)) (= :bool (:kind col)))
           (not (contains? val-set nil)))
      (let [v2c (:val->code col)
            card (long (:card col))
            words (long (max 1 (quot (+ card 31) 32)))
            cbits (long-array words)
            any? (volatile! false)]
        (doseq [v val-set]
          (when-some [c (get v2c v)]
            (set-valid-bit! cbits (long c))
            (vreset! any? true)))
        (if-not @any?
          (empty-rowsel ct)
          (let [sf (long-array (max 1 n-chunks))
                so (long-array (inc (max 1 n-chunks)))
                idx (long-array (max 1 n))
                hn (if (:has-nulls? col) 1 0)
                tot (filter-code-bitset-morsel-native! n (:data col) (:null-bits col) hn
                                                       cbits (dec card) sf so idx)
                rs {:n n :n-chunks n-chunks :seg-flags sf :seg-offs so :indices idx :count tot}]
            (intersect-rowsel ct in-sel rs))))

      :else
      (build-rowsel-from-pred ct in-sel #(contains? val-set (get % col-kw))))))

(defn- simple-cmp-shape? [expr]
  (and (vector? expr) (= 3 (count expr))
       (contains? op->code (nth expr 0))
       (let [a (nth expr 1) b (nth expr 2)]
         (or (and (col-kw? a) (cmp-const? b))
             (and (col-kw? b) (cmp-const? a))))))

(defn- compound-arithmetic-expr? [expr]
  (and (vector? expr)
       (some (fn [x] (and (vector? x) (contains? jit-arith-ops (nth x 0 nil))))
             (tree-seq vector? seq expr))))

(defn select-rows
  "Evaluate a Relatum-style predicate expression against columnar table `ct`,
   returning a three-tier morsel `rowsel`. Uses zone-map chunk skipping,
   `^{:specialize [op]}` native morsel filters, and `(jolt.native/jit?)`-gated
   `native-fn` fusion for compound numeric arithmetic expressions."
  ([ct expr] (select-rows ct nil expr))
  ([ct in-sel expr]
   (let [n (long (:n ct))
         n-chunks (long (:n-chunks ct))]
     (cond
       (zero? n) (empty-rowsel ct)
       (true? expr) (or in-sel (all-rowsel ct))
       (or (false? expr) (nil? expr)) (empty-rowsel ct)

       (col-kw? expr)
       (let [col (get (:columns ct) expr)]
         (cond
           (nil? col) (empty-rowsel ct)
           (= :bool (:kind col)) (filter-simple-cmp ct in-sel OP-EQ expr true)
           (or (= :int (:kind col)) (= :real (:kind col)) (= :dict (:kind col)))
           (filter-simple-cmp ct in-sel OP-NE expr nil)
           :else
           (build-rowsel-from-pred ct in-sel #(boolean (get % expr)))))

       (not (vector? expr))
       (if (fn? expr)
         (build-rowsel-from-pred ct in-sel expr)
         (if expr (or in-sel (all-rowsel ct)) (empty-rowsel ct)))

       (empty? expr) (or in-sel (all-rowsel ct))

       (escaped-const? expr)
       (if (unwrap-const expr) (or in-sel (all-rowsel ct)) (empty-rowsel ct))

       :else
       (or (when (and (nil? in-sel) (compound-arithmetic-expr? expr))
             (try-jit-fused-filter ct expr))
           (let [op (nth expr 0)]
             (cond
               ;; Simple comparison [op :col const] or [op const :col]
               (simple-cmp-shape? expr)
               (let [opc (get op->code op)
                     a (nth expr 1) b (nth expr 2)]
                 (if (col-kw? a)
                   (filter-simple-cmp ct in-sel opc a (unwrap-const b))
                   (filter-simple-cmp ct in-sel (get flip-op opc) b (unwrap-const a))))

               ;; Set membership [contains? #{...} :col] (or with escaped set)
               (and (identical? contains? op) (= 3 (count expr))
                    (set? (unwrap-const (nth expr 1))) (col-kw? (nth expr 2)))
               (filter-contains-set ct in-sel (unwrap-const (nth expr 1)) (nth expr 2))

               ;; [nil? :col] / [some? :col]
               (and (identical? nil? op) (= 2 (count expr)) (col-kw? (nth expr 1)))
               (filter-simple-cmp ct in-sel OP-EQ (nth expr 1) nil)

               (and (identical? some? op) (= 2 (count expr)) (col-kw? (nth expr 1)))
               (filter-simple-cmp ct in-sel OP-NE (nth expr 1) nil)

               ;; [:and p1 p2 ...] — refine morsel-by-morsel (uses zone maps on each step!)
               (= :and op)
               (let [args (subvec expr 1)]
                 (if (empty? args)
                   (or in-sel (all-rowsel ct))
                   (reduce (fn [sel sub]
                             (if (and sel (zero? (long (:count sel))))
                               (reduced sel)
                               (select-rows ct sel sub)))
                           in-sel
                           args)))

               ;; [:or p1 p2 ...] — short-circuiting over unmatched rows
               (= :or op)
               (let [args (subvec expr 1)
                     target-cnt (if in-sel (long (:count in-sel)) n)]
                 (cond
                   (or (empty? args) (zero? target-cnt))
                   (empty-rowsel ct)

                   :else
                   (reduce (fn [acc sub]
                             (cond
                               (nil? acc)
                               (let [s1 (select-rows ct in-sel sub)]
                                 (if (= (long (:count s1)) target-cnt)
                                   (reduced s1)
                                   s1))

                               (zero? (long (:count acc)))
                               (let [s2 (select-rows ct in-sel sub)]
                                 (if (= (long (:count s2)) target-cnt)
                                   (reduced s2)
                                   s2))

                               (= (long (:count acc)) target-cnt)
                               (reduced acc)

                               :else
                               (let [rem (intersect-rowsel ct in-sel (not-rowsel ct acc))
                                     s2 (select-rows ct rem sub)]
                                 (if (zero? (long (:count s2)))
                                   acc
                                   (let [of (long-array (max 1 n-chunks))
                                         oo (long-array (inc (max 1 n-chunks)))
                                         oi (long-array (max 1 n))
                                         tot (rowsel-or-native! n
                                                                (:seg-flags acc) (:seg-offs acc) (:indices acc)
                                                                (:seg-flags s2) (:seg-offs s2) (:indices s2)
                                                                of oo oi)
                                         merged {:n n :n-chunks n-chunks :seg-flags of :seg-offs oo :indices oi :count tot}]
                                     (if (= tot target-cnt)
                                       (reduced merged)
                                       merged))))))
                           nil
                           args)))

               ;; [:not p]
               (and (= :not op) (= 2 (count expr)))
               (let [sub (select-rows ct in-sel (nth expr 1))]
                 (intersect-rowsel ct in-sel (not-rowsel ct sub)))

               ;; Try JIT fused filter for arbitrary numeric expression tree, else relatum.engine.expr/row-fn
               :else
               (if-some [rs (try-jit-fused-filter ct expr)]
                 (intersect-rowsel ct in-sel rs)
                 (fallback-rowsel ct in-sel expr)))))))))

(defn rowsel-indices
  "Materialize a rowsel's matching row indices as a compact `^longs` array."
  [sel]
  (let [n (long (:n sel))
        n-chunks (long (:n-chunks sel))
        tot (long (:count sel))
        out (long-array tot)
        sf ^longs (:seg-flags sel)
        so ^longs (:seg-offs sel)
        idx ^longs (:indices sel)]
    (when (pos? tot)
      (native [^long n ^long n-chunks ^longs sf ^longs so ^longs idx ^longs out]
        (loop [c 0 p 0]
          (when (< c n-chunks)
            (let [fl (aget sf c)]
              (if (= fl 1)
                (let [start (bit-shift-left c 10)
                      end-raw (+ start 1024)
                      end (if (< end-raw n) end-raw n)
                      np (loop [i start q p]
                           (if (< i end)
                             (do (aset out q i) (recur (inc i) (inc q)))
                             q))]
                  (recur (inc c) np))
                (if (= fl 2)
                  (let [s (aget so c) e (aget so (inc c))
                        np (loop [k s q p]
                             (if (< k e)
                               (do (aset out q (aget idx k)) (recur (inc k) (inc q)))
                               q))]
                    (recur (inc c) np))
                  (recur (inc c) p))))))
        nil))
    out))

(defn rows
  "Materialize the row maps selected by `sel` (or all rows of `ct` when `sel` is nil)."
  ([ct] (:rows ct))
  ([ct sel]
   (if (nil? sel)
     (:rows ct)
     (let [tot (long (:count sel))]
       (if (zero? tot)
         []
         (if (= tot (long (:n ct)))
           (:rows ct)
           (let [idxs ^longs (rowsel-indices sel)
                 src (:rows ct)
                 out (transient [])]
             (dotimes [k tot]
               (conj! out (nth src (aget idxs k))))
             (persistent! out))))))))

(defn filter
  "Filter columnar table `ct` by predicate `expr`, returning matching row maps."
  [ct expr]
  (rows ct (select-rows ct expr)))

;; ---------------------------------------------------------------------------
;; Count-distinct (exact & HyperLogLog)

(defn count-distinct-approx
  "Approximate number of distinct non-nil values in `col-kw` using native
   HyperLogLog (p=12, 4096 registers, ~1.6% standard error). Works on :int and
   :dict columns (with optional rowsel)."
  ([ct col-kw] (count-distinct-approx ct nil col-kw))
  ([ct sel col-kw]
   (let [n (long (:n ct))
         col (get (:columns ct) col-kw)]
     (cond
       (or (zero? n) (nil? col)) 0
       (and sel (zero? (long (:count sel)))) 0
       (or (= :int (:kind col)) (= :dict (:kind col)) (= :bool (:kind col)))
       (let [use-sel (if sel 1 0)
             sf (if sel (:seg-flags sel) dummy-longs)
             so (if sel (:seg-offs sel) dummy-longs)
             idx (if sel (:indices sel) dummy-longs)
             hn (if (:has-nulls? col) 1 0)]
         (hll-count-distinct-long-native n (:data col) (:null-bits col) hn use-sel sf so idx))
       :else
       ;; Generic fallback for :real / :obj
       (let [rs (rows ct sel)]
         (count (into #{} (keep col-kw) rs)))))))

(defn count-distinct
  "Exact number of distinct non-nil values in `col-kw` (with optional rowsel).
   Uses a native bitset for :dict/:bool and a stack-allocated 64-slot recent-value
   cache + open-addressing hash set for :int."
  ([ct col-kw] (count-distinct ct nil col-kw))
  ([ct sel col-kw]
   (let [n (long (:n ct))
         col (get (:columns ct) col-kw)]
     (cond
       (or (zero? n) (nil? col)) 0
       (and sel (zero? (long (:count sel)))) 0
       (and (nil? sel) (= :bool (:kind col)))
       ;; Whole-table exact distinct count for :bool is tracked in build-bool-column (0/1/2)
       (long (:distinct-count col))
       (and (nil? sel) (= :dict (:kind col)))
       ;; Whole-table exact distinct count for dict is already O(1)!
       (long (:card col))
       (or (= :dict (:kind col)) (= :bool (:kind col)))
       (let [hn (if (:has-nulls? col) 1 0)]
         (count-distinct-dict-native n (:data col) (:null-bits col) hn (long (:card col))
                                     1 (:seg-flags sel) (:seg-offs sel) (:indices sel)))
       (= :int (:kind col))
       (let [use-sel (if sel 1 0)
             sf (if sel (:seg-flags sel) dummy-longs)
             so (if sel (:seg-offs sel) dummy-longs)
             idx (if sel (:indices sel) dummy-longs)
             hn (if (:has-nulls? col) 1 0)
             cap (next-pow2 (max 16 (* 2 (if sel (long (:count sel)) n))))]
         (count-distinct-long-native n (:data col) (:null-bits col) hn cap use-sel sf so idx))
       :else
       (count (into #{} (keep col-kw) (rows ct sel)))))))

;; ---------------------------------------------------------------------------
;; Whole-table and filtered aggregates (zone-map accelerated)

(defn- agg-col-stats
  ([ct sel col-kw] (agg-col-stats ct sel col-kw #{:count :sum :min :max}))
  ([ct sel col-kw needed-ops]
   (let [n (long (:n ct))
         col (get (:columns ct) col-kw)
         use-sel (if sel 1 0)
         sf (if sel (:seg-flags sel) dummy-longs)
         so (if sel (:seg-offs sel) dummy-longs)
         idx (if sel (:indices sel) dummy-longs)]
     (cond
       (or (zero? n) (nil? col) (and sel (zero? (long (:count sel)))))
       {:count 0 :sum (if (= :real (:kind col)) 0.0 0) :min nil :max nil}

       (= :int (:kind col))
       (let [out (long-array 4)
             hn (if (:has-nulls? col) 1 0)
             zm-ok (if (:zm-sum-ok? col) 1 0)]
         (try
           (let [cnt (agg-long-rowsel-native! n (:data col) (:null-bits col) hn
                                              (:zm-min col) (:zm-max col) (:zm-sum col) (:zm-cnt col) zm-ok
                                              use-sel sf so idx 1 out)]
             {:count cnt
              :sum (aget out 1)
              :min (when (pos? cnt) (aget out 2))
              :max (when (pos? cnt) (aget out 3))})
           (catch Exception _
             ;; Overflow in int64/fixnum sum -> compute count/min/max natively and sum with +'
             (let [cnt (agg-long-rowsel-native! n (:data col) (:null-bits col) hn
                                                (:zm-min col) (:zm-max col) (:zm-sum col) (:zm-cnt col) 0
                                                use-sel sf so idx 0 out)
                   big-sum (if (contains? needed-ops :sum)
                             (reduce (fn [acc row]
                                       (if-some [v (get row col-kw)] (+' acc v) acc))
                                     0 (rows ct sel))
                             0)]
               {:count cnt
                :sum big-sum
                :min (when (pos? cnt) (aget out 2))
                :max (when (pos? cnt) (aget out 3))}))))

       (= :real (:kind col))
       (let [out-cnt (long-array 1)
             out-d (double-array 3)
             hn (if (:has-nulls? col) 1 0)
             cnt (agg-double-rowsel-native! n (:data col) (:null-bits col) hn
                                            (:zm-min col) (:zm-max col) (:zm-sum col) (:zm-cnt col)
                                            (:zm-has-nan col)
                                            use-sel sf so idx out-cnt out-d)]
         {:count cnt
          :sum (if (pos? cnt) (aget out-d 0) 0.0)
          :min (when (pos? cnt) (aget out-d 1))
          :max (when (pos? cnt) (aget out-d 2))})

       :else
       (let [need-sum? (contains? needed-ops :sum)
             need-min? (contains? needed-ops :min)
             need-max? (contains? needed-ops :max)]
         (if (and (not need-sum?) (not need-min?) (not need-max?))
           ;; Count-only fast path: never call compare or +'
           (let [cnt (if (not (:has-nulls? col))
                       (if sel (long (:count sel)) n)
                       (reduce (fn [^long acc row]
                                 (if (some? (get row col-kw)) (unchecked-inc acc) acc))
                               0
                               (rows ct sel)))]
             {:count cnt :sum 0 :min nil :max nil})
           (let [rs (rows ct sel)
                 rn (count rs)]
             (loop [i 0 cnt 0 sum 0 has-num? false mn nil mx nil]
               (if (< i rn)
                 (let [v (get (nth rs i) col-kw)]
                   (if (nil? v)
                     (recur (unchecked-inc i) cnt sum has-num? mn mx)
                     (let [cnt' (unchecked-inc cnt)
                           num? (and need-sum? (number? v))
                           sum' (if num? (+' sum v) sum)
                           mn' (if need-min?
                                 (if (zero? cnt) v (if (neg? (compare v mn)) v mn))
                                 mn)
                           mx' (if need-max?
                                 (if (zero? cnt) v (if (pos? (compare v mx)) v mx))
                                 mx)]
                       (recur (unchecked-inc i) cnt' sum' (or has-num? num?) mn' mx'))))
                 {:count cnt
                  :sum (if has-num? sum 0)
                  :min mn
                  :max mx})))))))))

(defn aggregate
  "Compute aggregates over `ct` (optionally filtered by `sel`).
   `aggs` is a map or sequence of `[binding agg-spec]` pairs where `agg-spec` is:
   - `[:count]` (row count)
   - `[:count :col]` (non-nil count of :col)
   - `[:sum :col]`, `[:min :col]`, `[:max :col]`, `[:avg :col]`
   - `[:count-distinct :col]`
   - `[:count-distinct-approx :col]` (HyperLogLog)

   Whole-table numeric aggregates run in O(N/1024) from chunk zone maps."
  ([ct aggs] (aggregate ct nil aggs))
  ([ct sel aggs]
   (let [pairs (if (map? aggs) (seq aggs) aggs)
         row-count (if sel (long (:count sel)) (long (:n ct)))
         col->ops (reduce (fn [m [_ [op col-kw]]]
                            (if (and col-kw (#{:count :sum :min :max :avg} op))
                              (let [ops (if (= :avg op) [:count :sum] [op])]
                                (update m col-kw (fnil into #{}) ops))
                              m))
                          {}
                          pairs)
         stats-cache (volatile! {})
         get-stats (fn [col-kw]
                     (or (get @stats-cache col-kw)
                         (let [st (agg-col-stats ct sel col-kw (get col->ops col-kw #{:count :sum :min :max}))]
                           (vswap! stats-cache assoc col-kw st)
                           st)))]
     (reduce (fn [m [binding spec]]
               (let [[op col-kw] spec
                     v (case op
                         :count (if col-kw (:count (get-stats col-kw)) row-count)
                         :sum (:sum (get-stats col-kw))
                         :min (:min (get-stats col-kw))
                         :max (:max (get-stats col-kw))
                         :avg (let [st (get-stats col-kw)
                                    c (long (:count st))]
                                (if (pos? c) (/ (double (:sum st)) (double c)) nil))
                         :count-distinct (count-distinct ct sel col-kw)
                         :count-distinct-approx (count-distinct-approx ct sel col-kw)
                         (throw (ex-info (str "Unknown columnar aggregate op: " op) {:op op :spec spec})))]
                 (assoc m binding v)))
             {}
             pairs))))

;; ---------------------------------------------------------------------------
;; Dense direct-index group-by + mixed-radix composite key compaction

(defn- dense-key-domain
  "If column `col-kw` has a bounded dense integer domain (<= DENSE-GROUP-LIMIT),
   return `{:arr ^longs :nb ^longs :hn 0|1 :offset long :size long :decode fn}`."
  [ct col-kw]
  (when-some [col (get (:columns ct) col-kw)]
    (case (:kind col)
      (:dict :bool)
      (let [card (long (:card col))
            c2v (:code->val col)]
        (when (<= card DENSE-GROUP-LIMIT)
          {:arr (:data col) :nb (:null-bits col) :hn (if (:has-nulls? col) 1 0)
           :offset 0 :size card :has-nulls? (:has-nulls? col)
           :decode (fn [^long g] (if (< g card) (nth c2v g) nil))}))

      :int
      (let [n-chunks (long (:n-chunks col))
            zm-min ^longs (:zm-min col)
            zm-max ^longs (:zm-max col)
            zm-cnt ^longs (:zm-cnt col)]
        (loop [c 0 has false mn 0 mx 0]
          (if (< c n-chunks)
            (if (pos? (aget zm-cnt c))
              (let [a (aget zm-min c) b (aget zm-max c)]
                (if has
                  (recur (unchecked-inc c) true (min mn a) (max mx b))
                  (recur (unchecked-inc c) true a b)))
              (recur (unchecked-inc c) has mn mx))
            (when has
              (let [span (inc (- mx mn))]
                (when (and (pos? span) (<= span DENSE-GROUP-LIMIT))
                  {:arr (:data col) :nb (:null-bits col) :hn (if (:has-nulls? col) 1 0)
                   :offset mn :size span :has-nulls? (:has-nulls? col)
                   :decode (fn [^long g] (if (< g span) (+ mn g) nil))}))))))

      nil)))

(defn- resolve-dense-groups
  "Resolve 1 or 2 group columns into a dense direct-index group descriptor, or nil
   to fall back to generic Clojure group-by."
  [ct group-cols]
  (case (count group-cols)
    1
    (when-some [d0 (dense-key-domain ct (nth group-cols 0))]
      (let [c0 (nth group-cols 0)
            sz (long (:size d0))
            ngroups (if (:has-nulls? d0) (inc sz) sz)]
        (when (and (pos? ngroups) (<= ngroups DENSE-GROUP-LIMIT))
          {:gids (:arr d0) :g-nb (:nb d0) :g-hn (long (:hn d0))
           :g-off (long (:offset d0)) :null-gid sz :ngroups ngroups
           :decode-row (fn [^long g] {c0 ((:decode d0) g)})})))

    2
    (when-some [d0 (dense-key-domain ct (nth group-cols 0))]
      (when-some [d1 (dense-key-domain ct (nth group-cols 1))]
        (let [c0 (nth group-cols 0)
              c1 (nth group-cols 1)
              s0 (long (:size d0))
              s1 (long (:size d1))
              str0 (inc s0)
              str1 (inc s1)
              ngroups (* str0 str1)]
          (when (and (pos? ngroups) (<= ngroups DENSE-GROUP-LIMIT))
            (let [n (long (:n ct))
                  packed (long-array (max 1 n))]
              (when (pos? n)
                (pack-composite2-native! n
                                         (:arr d0) (:nb d0) (long (:hn d0)) (long (:offset d0)) s0
                                         (:arr d1) (:nb d1) (long (:hn d1)) (long (:offset d1)) s1
                                         packed))
              {:gids packed :g-nb dummy-longs :g-hn 0
               :g-off 0 :null-gid (dec ngroups) :ngroups ngroups
               :decode-row (fn [^long g]
                             (let [g0 (quot g str1)
                                   g1 (rem g str1)]
                               {c0 ((:decode d0) g0)
                                c1 ((:decode d1) g1)}))})))))

    nil))

(defn- copy-longs ^longs [^longs src ^long len]
  (let [dst (long-array len)]
    (dotimes [i len] (aset dst i (aget src i)))
    dst))

(defn- zero-longs! [^longs arr]
  (dotimes [i (alength arr)] (aset arr i 0))
  arr)

(defn- groupby-dense-obj-nonnull-count!
  "Count non-nil rows of an :obj value column per dense group ID."
  [^long n ^longs gids ^longs g-nb ^long g-hn ^long g-off ^long null-gid
   ^objects data sel ^longs vcnt]
  (if sel
    (let [idxs ^longs (rowsel-indices sel)
          tot (alength idxs)]
      (loop [k 0]
        (when (< k tot)
          (let [ri (aget idxs k)]
            (when (some? (aget data ri))
              (let [g (if (and (pos? g-hn)
                               (zero? (bit-and (aget g-nb (bit-shift-right ri 5))
                                               (bit-shift-left 1 (bit-and ri 31)))))
                        null-gid
                        (- (aget gids ri) g-off))]
                (aset vcnt g (unchecked-inc (aget vcnt g))))))
          (recur (unchecked-inc k)))))
    (loop [ri 0]
      (when (< ri n)
        (when (some? (aget data ri))
          (let [g (if (and (pos? g-hn)
                           (zero? (bit-and (aget g-nb (bit-shift-right ri 5))
                                           (bit-shift-left 1 (bit-and ri 31)))))
                    null-gid
                    (- (aget gids ri) g-off))]
            (aset vcnt g (unchecked-inc (aget vcnt g)))))
        (recur (unchecked-inc ri)))))
  vcnt)

(defn- agg-bucket-rows
  "Compute aggregate `pairs` directly over a bucket's row vector `grp`,
   preserving parent column `:kind` (e.g. `:real` -> 0.0 empty sum) and
   avoiding per-bucket `columnize-rows` rebuilds."
  [grp parent-cols pairs]
  (let [row-count (count grp)
        col->ops (reduce (fn [m [_ [op col-kw]]]
                           (if (and col-kw (#{:count :sum :min :max :avg} op))
                             (let [ops (if (= :avg op) [:count :sum] [op])]
                               (update m col-kw (fnil into #{}) ops))
                             m))
                         {}
                         pairs)
        col-stats
        (reduce-kv
          (fn [m col-kw needed-ops]
            (let [kind (:kind (get parent-cols col-kw))
                  need-sum? (contains? needed-ops :sum)
                  need-min? (contains? needed-ops :min)
                  need-max? (contains? needed-ops :max)]
              (loop [i 0 cnt 0 sum (if (= :real kind) 0.0 0) has-num? (= :real kind) mn nil mx nil]
                (if (< i row-count)
                  (let [v (get (nth grp i) col-kw)]
                    (if (nil? v)
                      (recur (unchecked-inc i) cnt sum has-num? mn mx)
                      (let [cnt' (unchecked-inc cnt)
                            sum' (if need-sum?
                                   (cond
                                     (= :real kind) (+ (double sum) (double v))
                                     (number? v) (+' sum v)
                                     :else sum)
                                   sum)
                            has-num?' (or has-num? (and need-sum? (number? v)))
                            mn' (if need-min?
                                  (if (zero? cnt) v (if (neg? (compare v mn)) v mn))
                                  mn)
                            mx' (if need-max?
                                  (if (zero? cnt) v (if (pos? (compare v mx)) v mx))
                                  mx)]
                        (recur (unchecked-inc i) cnt' sum' has-num?' mn' mx'))))
                  (assoc m col-kw {:count cnt
                                   :sum (if (= :real kind) (double sum) (if has-num? sum 0))
                                   :min mn
                                   :max mx})))))
          {}
          col->ops)]
    (reduce (fn [m [binding spec]]
              (let [[op col-kw] spec
                    v (case op
                        :count (if col-kw (:count (get col-stats col-kw)) row-count)
                        :sum (:sum (get col-stats col-kw))
                        :min (:min (get col-stats col-kw))
                        :max (:max (get col-stats col-kw))
                        :avg (let [st (get col-stats col-kw)
                                   c (long (:count st))]
                               (if (pos? c) (/ (double (:sum st)) (double c)) nil))
                        (:count-distinct :count-distinct-approx)
                        (let [s (transient #{})]
                          (dotimes [i row-count]
                            (let [v (get (nth grp i) col-kw)]
                              (when (some? v) (conj! s v))))
                          (count (persistent! s)))
                        (throw (ex-info (str "Unknown columnar aggregate op: " op) {:op op :spec spec})))]
                (assoc m binding v)))
            {}
            pairs)))

(defn group-by
  "Group rows of `ct` (optionally filtered by `sel`) by `group-cols` and compute
   `aggs` (`[binding [op col?]]` pairs).
   Uses zero-hash dense direct-index native kernels for single and 2-column
   composite bounded-domain keys (dict, bool, bounded int); falls back cleanly
   for arbitrary high-cardinality keys."
  ([ct group-cols aggs] (group-by ct nil group-cols aggs))
  ([ct sel group-cols aggs]
   (let [group-cols (vec group-cols)
         pairs (vec (if (map? aggs) (seq aggs) aggs))
         n (long (:n ct))]
     (cond
       (or (zero? n) (and sel (zero? (long (:count sel)))))
       (if (empty? group-cols) [(aggregate ct sel pairs)] [])

       (empty? group-cols)
       [(aggregate ct sel pairs)]

       :else
       (let [dense (resolve-dense-groups ct group-cols)
             simple-aggs? (every? (fn [[_ [op col-kw]]]
                                    (or (= :count op)
                                        (and (#{:sum :min :max :avg} op)
                                             (let [k (:kind (get (:columns ct) col-kw))]
                                               (or (= :int k) (= :real k))))))
                                  pairs)]
         (if (and dense simple-aggs?)
           (let [{:keys [gids g-nb g-hn g-off null-gid ngroups decode-row]} dense
                 ng (long ngroups)
                 use-sel (if sel 1 0)
                 sf (if sel (:seg-flags sel) dummy-longs)
                 so (if sel (:seg-offs sel) dummy-longs)
                 idx (if sel (:indices sel) dummy-longs)
                 row-cnt (long-array ng)
                 _ (groupby-dense-count-native! n gids g-nb g-hn g-off null-gid use-sel sf so idx row-cnt)
                 ;; Compute per-value-column stats once across all groups
                 val-cols (vec (distinct (keep (fn [[_ [_ col-kw]]] col-kw) pairs)))
                 col-stats
                 (reduce
                   (fn [m col-kw]
                     (let [col (get (:columns ct) col-kw)]
                       (if (nil? col)
                         m
                         (let [hn (if (:has-nulls? col) 1 0)]
                           (case (:kind col)
                             :int
                             (let [vcnt (long-array ng)
                                   vsum (long-array ng)
                                   vmin (long-array ng)
                                   vmax (long-array ng)
                                   sum-ok? (try
                                             (groupby-dense-long-native!
                                               n gids g-nb g-hn g-off null-gid
                                               (:data col) (:null-bits col) hn
                                               use-sel sf so idx 1 vcnt vsum vmin vmax)
                                             true
                                             (catch Exception _
                                               (zero-longs! vcnt)
                                               (groupby-dense-long-native!
                                                 n gids g-nb g-hn g-off null-gid
                                                 (:data col) (:null-bits col) hn
                                                 use-sel sf so idx 0 vcnt vsum vmin vmax)
                                               false))]
                               (assoc m col-kw {:kind :int :vcnt vcnt :vsum vsum :vmin vmin :vmax vmax :sum-ok? sum-ok?}))
                             :real
                             (let [vcnt (long-array ng)
                                   vsum (double-array ng)
                                   vmin (double-array ng)
                                   vmax (double-array ng)]
                               (groupby-dense-double-native!
                                 n gids g-nb g-hn g-off null-gid
                                 (:data col) (:null-bits col) hn
                                 use-sel sf so idx vcnt vsum vmin vmax)
                               (assoc m col-kw {:kind :real :vcnt vcnt :vsum vsum :vmin vmin :vmax vmax}))
                             (:dict :bool)
                             (if (:has-nulls? col)
                               (let [vcnt (long-array ng)]
                                 (groupby-dense-nonnull-count-native!
                                   n gids g-nb g-hn g-off null-gid
                                   (:null-bits col) hn
                                   use-sel sf so idx vcnt)
                                 (assoc m col-kw {:kind (:kind col) :vcnt vcnt}))
                               (assoc m col-kw {:kind (:kind col) :vcnt row-cnt}))
                             :obj
                             (if (:has-nulls? col)
                               (let [vcnt (long-array ng)]
                                 (groupby-dense-obj-nonnull-count!
                                   n gids g-nb g-hn g-off null-gid
                                   (:data col) sel vcnt)
                                 (assoc m col-kw {:kind :obj :vcnt vcnt}))
                               (assoc m col-kw {:kind :obj :vcnt row-cnt}))
                             m)))))
                   {}
                   val-cols)
                 ;; Check if any int sum overflowed and needs exact bigint sum fallback
                 overflow-cols (set (keep (fn [[k st]] (when (and (= :int (:kind st)) (not (:sum-ok? st))) k)) col-stats))
                 big-sums (when (seq overflow-cols)
                            (let [src (:rows ct)
                                  idxs (when sel (rowsel-indices sel))
                                  tot (if sel (long (:count sel)) n)]
                              (loop [k 0 acc {}]
                                (if (< k tot)
                                  (let [ri (if sel (aget ^longs idxs k) k)
                                        g (if (and (pos? g-hn)
                                                   (zero? (bit-and (aget ^longs g-nb (bit-shift-right ri 5))
                                                                   (bit-shift-left 1 (bit-and ri 31)))))
                                            null-gid
                                            (- (aget ^longs gids ri) g-off))
                                        row (nth src ri)
                                        acc' (reduce (fn [a ckw]
                                                       (if-some [v (get row ckw)]
                                                         (update-in a [ckw g] (fnil +' 0) v)
                                                         a))
                                                     acc overflow-cols)]
                                    (recur (unchecked-inc k) acc'))
                                  acc))))
                 out (transient [])]
             (dotimes [g ng]
               (let [rc (aget row-cnt g)]
                 (when (pos? rc)
                   (let [base (decode-row g)
                         row (reduce (fn [r [binding [op col-kw]]]
                                       (let [st (when col-kw (get col-stats col-kw))
                                             v (case op
                                                 :count (if col-kw (if st (aget ^longs (:vcnt st) g) 0) rc)
                                                 :sum (if (= :int (:kind st))
                                                        (if (:sum-ok? st)
                                                          (aget ^longs (:vsum st) g)
                                                          (get-in big-sums [col-kw g] 0))
                                                        (aget ^doubles (:vsum st) g))
                                                 :min (let [vc (aget ^longs (:vcnt st) g)]
                                                        (when (pos? vc)
                                                          (if (= :int (:kind st))
                                                            (aget ^longs (:vmin st) g)
                                                            (aget ^doubles (:vmin st) g))))
                                                 :max (let [vc (aget ^longs (:vcnt st) g)]
                                                        (when (pos? vc)
                                                          (if (= :int (:kind st))
                                                            (aget ^longs (:vmax st) g)
                                                            (aget ^doubles (:vmax st) g))))
                                                 :avg (let [vc (aget ^longs (:vcnt st) g)]
                                                        (when (pos? vc)
                                                          (let [sm (if (= :int (:kind st))
                                                                     (if (:sum-ok? st)
                                                                       (double (aget ^longs (:vsum st) g))
                                                                       (double (get-in big-sums [col-kw g] 0)))
                                                                     (aget ^doubles (:vsum st) g))]
                                                            (/ sm (double vc))))))]
                                         (assoc r binding v)))
                                     base
                                     pairs)]
                     (conj! out row)))))
             (persistent! out))
           ;; Fallback for >2 group cols, high-cardinality keys, or count-distinct aggs
           (let [src (rows ct sel)
                 gfn (if (= 1 (count group-cols))
                       (let [c (nth group-cols 0)] #(vector (get % c)))
                       (apply juxt group-cols))
                 buckets (clj/group-by gfn src)
                 parent-cols (:columns ct)]
             (mapv (fn [[gvals grp]]
                     (merge (zipmap group-cols gvals)
                            (agg-bucket-rows grp parent-cols pairs)))
                   buckets))))))))

;; ---------------------------------------------------------------------------
;; Fused filter + bounded-heap Top-K with chunk-extremum bound pruning

(defn top-k-indices
  "Return the top `k` row indices of `ct` (optionally filtered by `sel`) sorted
   by `sort-col` in direction `dir` (`:asc` or `:desc`). Uses a native bounded
   binary heap with O(1) chunk-extremum bound pruning."
  ([ct k sort-col] (top-k-indices ct nil k sort-col :asc))
  ([ct k sort-col dir] (top-k-indices ct nil k sort-col dir))
  ([ct sel k sort-col dir]
   (let [k (long k)
         n (long (:n ct))
         col (get (:columns ct) sort-col)
         desc (if (= :desc dir) 1 0)
         avail (if sel (long (:count sel)) n)
         cap (min k avail)]
     (cond
       (or (<= cap 0) (zero? n) (nil? col))
       (long-array 0)

       (or (= :int (:kind col)) (= :real (:kind col)))
       (let [use-sel (if sel 1 0)
             sf (if sel (:seg-flags sel) dummy-longs)
             so (if sel (:seg-offs sel) dummy-longs)
             idx (if sel (:indices sel) dummy-longs)
             hn (if (:has-nulls? col) 1 0)
             ;; Handle null rows cleanly: in Clojure compare, nil sorts smallest
             ;; (first in :asc, last in :desc). When there are no nulls, run purely native.
             out (long-array cap)
             got (if (= :int (:kind col))
                   (topk-long-native! n (:data col) (:null-bits col) hn
                                      (:zm-min col) (:zm-max col) (:zm-cnt col)
                                      use-sel sf so idx cap desc out)
                   (topk-double-native! n (:data col) (:null-bits col) hn
                                        (:zm-min col) (:zm-max col) (:zm-cnt col) (:zm-has-nan col)
                                        use-sel sf so idx cap desc out))]
         (if (not (:has-nulls? col))
           (if (= got cap) out (copy-longs out got))
           ;; Merge nil rows in exact Clojure compare order
           (let [all-idxs (if sel (rowsel-indices sel) nil)
                 src (:rows ct)
                 nil-rows (transient [])]
             (if sel
               (dotimes [m (alength ^longs all-idxs)]
                 (let [ri (aget ^longs all-idxs m)]
                   (when (nil? (get (nth src ri) sort-col))
                     (conj! nil-rows ri))))
               (dotimes [ri n]
                 (when (nil? (get (nth src ri) sort-col))
                   (conj! nil-rows ri))))
             (let [nils (persistent! nil-rows)
                   nnil (count nils)]
               (if (zero? nnil)
                 (if (= got cap) out (copy-longs out got))
                 (let [res (long-array cap)]
                   (if (zero? desc)
                     ;; :asc -> nils first, then smallest non-nils
                     (let [take-nils (min cap nnil)
                           rem-non (- cap take-nils)
                           take-non (min rem-non got)]
                       (dotimes [i take-nils] (aset res i (long (nth nils i))))
                       (dotimes [i take-non] (aset res (+ take-nils i) (aget out i)))
                       (let [tot (+ take-nils take-non)]
                         (if (= tot cap) res (copy-longs res tot))))
                     ;; :desc -> largest non-nils first, then nils
                     (let [take-non (min cap got)
                           rem-nils (- cap take-non)
                           take-nils (min rem-nils nnil)]
                       (dotimes [i take-non] (aset res i (aget out i)))
                       (dotimes [i take-nils] (aset res (+ take-non i) (long (nth nils i))))
                       (let [tot (+ take-non take-nils)]
                         (if (= tot cap) res (copy-longs res tot)))))))))))

       :else
       ;; Generic fallback for :dict / :obj
       (let [src (:rows ct)
             cands (if sel
                     (let [ai ^longs (rowsel-indices sel)]
                       (vec (for [m (range (alength ai))] (aget ai m))))
                     (vec (range n)))
             cmp (if (= :desc dir)
                   (fn [a b] (compare (get (nth src b) sort-col) (get (nth src a) sort-col)))
                   (fn [a b] (compare (get (nth src a) sort-col) (get (nth src b) sort-col))))
             sorted (take cap (sort cmp cands))
             out (long-array (count sorted))]
         (doseq [[i ri] (map-indexed vector sorted)] (aset out i (long ri)))
         out)))))

(defn top-k
  "Return the top `k` row maps of `ct` (optionally filtered by `sel`) sorted by
   `sort-col` in direction `dir` (`:asc` or `:desc`)."
  ([ct k sort-col] (top-k ct nil k sort-col :asc))
  ([ct k sort-col dir] (top-k ct nil k sort-col dir))
  ([ct sel k sort-col dir]
   (let [idxs ^longs (top-k-indices ct sel k sort-col dir)
         cnt (alength idxs)
         src (:rows ct)
         out (transient [])]
     (dotimes [i cnt]
       (conj! out (nth src (aget idxs i))))
     (persistent! out))))

;; ---------------------------------------------------------------------------
;; Native open-addressing hash join on :int or :dict columns

(defn- align-dict-probe-codes
  "Remap probe dictionary column's codes into build dictionary column's code space.
   Returns [remapped-codes ^longs, valid-bits ^longs, has-nulls?]."
  [bcol pcol]
  (let [bv2c (:val->code bcol)
        pc2v (:code->val pcol)
        pcard (long (:card pcol))
        remap (long-array (max 1 pcard))
        _ (dotimes [c pcard]
            (let [bc (get bv2c (nth pc2v c))]
              (aset remap c (if (some? bc) (long bc) -1))))
        np (long (:n pcol))
        pcodes ^longs (:data pcol)
        p-nb ^longs (:null-bits pcol)
        p-hn (if (:has-nulls? pcol) 1 0)
        out-codes (long-array (max 1 np))
        words (long (max 1 (quot (+ np 31) 32)))
        out-nb (long-array words)
        any-null (long-array 1)]
    (when (pos? np)
      (native [^long np ^longs pcodes ^longs p-nb ^long p-hn ^longs remap
               ^longs out-codes ^longs out-nb ^longs any-null]
        (loop [i 0 hn 0]
          (if (< i np)
            (if (valid-row? p-nb p-hn i)
              (let [mc (aget remap (aget pcodes i))]
                (if (>= mc 0)
                  (let [w (bit-shift-right i 5)
                        b (bit-and i 31)]
                    (aset out-codes i mc)
                    (aset out-nb w (bit-or (aget out-nb w) (bit-shift-left 1 b)))
                    (recur (inc i) hn))
                  (do (aset out-codes i -1) (recur (inc i) 1))))
              (do (aset out-codes i -1) (recur (inc i) 1)))
            (aset any-null 0 hn)))))
    [out-codes out-nb (pos? (aget any-null 0))]))

(defn hash-join
  "Native open-addressing equi-join between columnar tables `left-ct` and
   `right-ct` on `left-col` = `right-col`. Automatically builds on the smaller
   side, skips nil keys (Relatum join semantics), and uses a bloom bitset
   prefilter. Returns `{:left-idx ^longs :right-idx ^longs :count n}`."
  [left-ct right-ct left-col right-col]
  (let [nl (long (:n left-ct))
        nr (long (:n right-ct))
        lcol (get (:columns left-ct) left-col)
        rcol (get (:columns right-ct) right-col)]
    (if (or (zero? nl) (zero? nr) (nil? lcol) (nil? rcol))
      {:left-idx (long-array 0) :right-idx (long-array 0) :count 0}
      (let [lk (:kind lcol)
            rk (:kind rcol)]
        (cond
          (and (= :int lk) (= :int rk))
          (let [build-left? (<= nl nr)
                bcol (if build-left? lcol rcol)
                pcol (if build-left? rcol lcol)
                nb (long (:n bcol))
                np (long (:n pcol))
                cap (next-pow2 (max 16 (* 2 nb)))
                ht-head (long-array cap)
                ht-next (long-array (max 1 nb))
                bloom-words (long (max 1 (quot (+ (* 4 cap) 31) 32)))
                bloom (long-array bloom-words)
                b-hn (if (:has-nulls? bcol) 1 0)
                p-hn (if (:has-nulls? pcol) 1 0)
                total (hash-join-build-and-count-native!
                        nb (:data bcol) (:null-bits bcol) b-hn
                        np (:data pcol) (:null-bits pcol) p-hn
                        cap ht-head ht-next bloom)]
            (if (zero? total)
              {:left-idx (long-array 0) :right-idx (long-array 0) :count 0}
              (let [out-b (long-array total)
                    out-p (long-array total)]
                (hash-join-fill-native! (:data bcol) np (:data pcol) (:null-bits pcol) p-hn
                                        cap ht-head ht-next bloom out-b out-p)
                (if build-left?
                  {:left-idx out-b :right-idx out-p :count total}
                  {:left-idx out-p :right-idx out-b :count total}))))

          (and (or (= :dict lk) (= :bool lk))
               (or (= :dict rk) (= :bool rk)))
          (let [build-left? (<= nl nr)
                bcol (if build-left? lcol rcol)
                pcol (if build-left? rcol lcol)
                [pcodes p-nb p-hn?] (align-dict-probe-codes bcol pcol)
                nb (long (:n bcol))
                np (long (:n pcol))
                cap (next-pow2 (max 16 (* 2 nb)))
                ht-head (long-array cap)
                ht-next (long-array (max 1 nb))
                bloom-words (long (max 1 (quot (+ (* 4 cap) 31) 32)))
                bloom (long-array bloom-words)
                b-hn (if (:has-nulls? bcol) 1 0)
                p-hn (if p-hn? 1 0)
                total (hash-join-build-and-count-native!
                        nb (:data bcol) (:null-bits bcol) b-hn
                        np pcodes p-nb p-hn
                        cap ht-head ht-next bloom)]
            (if (zero? total)
              {:left-idx (long-array 0) :right-idx (long-array 0) :count 0}
              (let [out-b (long-array total)
                    out-p (long-array total)]
                (hash-join-fill-native! (:data bcol) np pcodes p-nb p-hn
                                        cap ht-head ht-next bloom out-b out-p)
                (if build-left?
                  {:left-idx out-b :right-idx out-p :count total}
                  {:left-idx out-p :right-idx out-b :count total}))))

          :else
          ;; Fallback Clojure hash join returning matched index pairs
          (let [lrows (:rows left-ct)
                rrows (:rows right-ct)
                ht (persistent!
                     (reduce (fn [m i]
                               (let [k (get (nth rrows i) right-col)]
                                 (if (nil? k)
                                   m
                                   (assoc! m k (conj (get m k []) i)))))
                             (transient {}) (range nr)))
                pairs (transient [])]
            (dotimes [i nl]
              (let [k (get (nth lrows i) left-col)]
                (when (some? k)
                  (when-some [js (get ht k)]
                    (doseq [j js] (conj! pairs [i j]))))))
            (let [ps (persistent! pairs)
                  tot (count ps)
                  ol (long-array tot)
                  or-arr (long-array tot)]
              (dotimes [m tot]
                (let [[li ri] (nth ps m)]
                  (aset ol m (long li))
                  (aset or-arr m (long ri))))
              {:left-idx ol :right-idx or-arr :count tot})))))))

(defn join-rows
  "Execute `hash-join` and materialize the merged row maps (right overwrites left,
   deduplicated in first-seen order to match Relatum's `:join` set semantics)."
  [left-ct right-ct left-col right-col]
  (let [{:keys [left-idx right-idx count]} (hash-join left-ct right-ct left-col right-col)
        cnt (long count)
        lrows (:rows left-ct)
        rrows (:rows right-ct)
        li ^longs left-idx
        ri ^longs right-idx]
    (if (zero? cnt)
      []
      (let [out (transient [])
            seen (volatile! (transient #{}))]
        (dotimes [k cnt]
          (let [row (conj (nth lrows (aget li k)) (nth rrows (aget ri k)))]
            (when-not (contains? @seen row)
              (vreset! seen (conj! @seen row))
              (conj! out row))))
        (persistent! out)))))
