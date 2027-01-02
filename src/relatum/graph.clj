(ns relatum.graph
  "CSR graph algorithms over an in-memory relatum database, which follows CSR layout.

  The engine stores row maps, not typed columns, so the boundary differs from
  flatiron: edges are maps {:src s :dst d :weight w} (any seq), and node
  values that are not integers are dictionary-encoded to dense long ids in
  first-seen order. Integer node values pass through as ids directly and the
  node count defaults to max id + 1, matching flatiron.

  Forward adjacency lists are sorted ascending by target id (keeping weights
  aligned), and reverse CSR is built lazily on first use. Results come back as
  seqs/vectors of row maps {:node value ...}, so they can be re-transacted
  into the database."
  (:require [jolt.native :refer [native defnative]]
            [relatum.engine :as rel]))

(defrecord Graph [^longs fwd-offsets ^longs fwd-targets
                  rev-csr
                  ^long n-nodes ^long n-edges ^doubles weights
                  node->id ids])

(def ^:private dummy-longs (long-array 1))
(def ^:private dummy-doubles (double-array 1))

;; ── Native sorting helpers (insertion <= 32, in-place heapsort > 32) ──
(defnative sift-down-long! [arr base root n]
  (let [v (aget arr (+ base root))]
    (loop [i root]
      (let [l (inc (bit-shift-left i 1))
            r (inc l)]
        (if (< l n)
          (let [lv (aget arr (+ base l))
                best (if (and (< r n) (> (aget arr (+ base r)) lv)) r l)
                bv (aget arr (+ base best))]
            (if (> bv v)
              (do
                (aset arr (+ base i) bv)
                (recur best))
              (aset arr (+ base i) v)))
          (aset arr (+ base i) v))))))

(defnative sort-slice-long! [arr lo hi]
  (let [n (- hi lo)]
    (when (> n 1)
      (if (<= n 32)
        (loop [i (inc lo)]
          (when (< i hi)
            (let [k (aget arr i)]
              (loop [j (dec i)]
                (if (and (>= j lo) (> (aget arr j) k))
                  (do
                    (aset arr (inc j) (aget arr j))
                    (recur (dec j)))
                  (aset arr (inc j) k))))
            (recur (inc i))))
        (do
          (loop [k (dec (unsigned-bit-shift-right n 1))]
            (when (>= k 0)
              (sift-down-long! arr lo k n)
              (recur (dec k))))
          (loop [end (dec n)]
            (when (pos? end)
              (let [top (aget arr lo)
                    last-idx (+ lo end)]
                (aset arr lo (aget arr last-idx))
                (aset arr last-idx top))
              (sift-down-long! arr lo 0 end)
              (recur (dec end)))))))))

(defnative sift-down-long-w! [arr wts base root n]
  (let [v (aget arr (+ base root))
        wv (aget wts (+ base root))]
    (loop [i root]
      (let [l (inc (bit-shift-left i 1))
            r (inc l)]
        (if (< l n)
          (let [li (+ base l)
                lv (aget arr li)
                lw (aget wts li)
                best (if (< r n)
                       (let [ri (+ base r)
                             rv (aget arr ri)
                             rw (aget wts ri)]
                         (if (or (> rv lv) (and (= rv lv) (> rw lw))) r l))
                       l)
                bi (+ base best)
                bv (aget arr bi)
                bw (aget wts bi)]
            (if (or (> bv v) (and (= bv v) (> bw wv)))
              (do
                (aset arr (+ base i) bv)
                (aset wts (+ base i) bw)
                (recur best))
              (do
                (aset arr (+ base i) v)
                (aset wts (+ base i) wv))))
          (do
            (aset arr (+ base i) v)
            (aset wts (+ base i) wv)))))))

(defnative sort-slice-long-w! [arr wts lo hi]
  (let [n (- hi lo)]
    (when (> n 1)
      (if (<= n 32)
        (loop [i (inc lo)]
          (when (< i hi)
            (let [k (aget arr i)
                  kw (aget wts i)]
              (loop [j (dec i)]
                (if (and (>= j lo)
                         (let [aj (aget arr j)]
                           (or (> aj k) (and (= aj k) (> (aget wts j) kw)))))
                  (do
                    (aset arr (inc j) (aget arr j))
                    (aset wts (inc j) (aget wts j))
                    (recur (dec j)))
                  (do
                    (aset arr (inc j) k)
                    (aset wts (inc j) kw)))))
            (recur (inc i))))
        (do
          (loop [k (dec (unsigned-bit-shift-right n 1))]
            (when (>= k 0)
              (sift-down-long-w! arr wts lo k n)
              (recur (dec k))))
          (loop [end (dec n)]
            (when (pos? end)
              (let [top (aget arr lo)
                    tw (aget wts lo)
                    last-idx (+ lo end)]
                (aset arr lo (aget arr last-idx))
                (aset wts lo (aget wts last-idx))
                (aset arr last-idx top)
                (aset wts last-idx tw))
              (sift-down-long-w! arr wts lo 0 end)
              (recur (dec end)))))))))

;; ── Native CSR construction kernels ───────────────────────────────────
(defn- build-csr-unweighted-native!
  [^longs key-arr ^longs tgt-arr ^longs off ^longs tgt ^long n-edges ^long n-nodes]
  (native [^longs key-arr ^longs tgt-arr ^longs off ^longs tgt ^long n-edges ^long n-nodes]
    (let [deg (long-array n-nodes)
          pos (long-array n-nodes)]
      (loop [i 0]
        (when (< i n-edges)
          (let [k (aget key-arr i)]
            (aset deg k (inc (aget deg k))))
          (recur (inc i))))
      (loop [i 0 cum 0]
        (when (< i n-nodes)
          (aset off i cum)
          (aset pos i cum)
          (recur (inc i) (+ cum (aget deg i)))))
      (aset off n-nodes n-edges)
      (loop [i 0]
        (when (< i n-edges)
          (let [k (aget key-arr i)
                p (aget pos k)]
            (aset tgt p (aget tgt-arr i))
            (aset pos k (inc p)))
          (recur (inc i))))
      (loop [u 0]
        (when (< u n-nodes)
          (sort-slice-long! tgt (aget off u) (aget off (inc u)))
          (recur (inc u)))))))

(defn- build-csr-weighted-native!
  [^longs key-arr ^longs tgt-arr ^doubles wt-arr ^longs off ^longs tgt ^doubles ow
   ^long n-edges ^long n-nodes]
  (native [^longs key-arr ^longs tgt-arr ^doubles wt-arr ^longs off ^longs tgt ^doubles ow
           ^long n-edges ^long n-nodes]
    (let [deg (long-array n-nodes)
          pos (long-array n-nodes)]
      (loop [i 0]
        (when (< i n-edges)
          (let [k (aget key-arr i)]
            (aset deg k (inc (aget deg k))))
          (recur (inc i))))
      (loop [i 0 cum 0]
        (when (< i n-nodes)
          (aset off i cum)
          (aset pos i cum)
          (recur (inc i) (+ cum (aget deg i)))))
      (aset off n-nodes n-edges)
      (loop [i 0]
        (when (< i n-edges)
          (let [k (aget key-arr i)
                p (aget pos k)]
            (aset tgt p (aget tgt-arr i))
            (aset ow p (aget wt-arr i))
            (aset pos k (inc p)))
          (recur (inc i))))
      (loop [u 0]
        (when (< u n-nodes)
          (sort-slice-long-w! tgt ow (aget off u) (aget off (inc u)))
          (recur (inc u)))))))

(defn- build-rev-csr-native!
  [^longs fo ^longs ft ^longs ro ^longs rt ^long nn ^long ne]
  (native [^longs fo ^longs ft ^longs ro ^longs rt ^long nn ^long ne]
    (let [deg (long-array nn)
          pos (long-array nn)]
      (loop [j 0]
        (when (< j ne)
          (let [v (aget ft j)]
            (aset deg v (inc (aget deg v))))
          (recur (inc j))))
      (loop [i 0 cum 0]
        (when (< i nn)
          (aset ro i cum)
          (aset pos i cum)
          (recur (inc i) (+ cum (aget deg i)))))
      (aset ro nn ne)
      (loop [u 0]
        (when (< u nn)
          (let [end (aget fo (inc u))]
            (loop [j (aget fo u)]
              (when (< j end)
                (let [v (aget ft j)
                      p (aget pos v)]
                  (aset rt p u)
                  (aset pos v (inc p)))
                (recur (inc j)))))
          (recur (inc u)))))))

(defn- rev-csr-pair
  "Return [rev-offsets rev-targets], built lazily from forward CSR on first use."
  [^Graph g]
  @(.rev-csr g))

;; ── Build helpers ─────────────────────────────────────────────────────
(def ^:private max-node-id 2147483645) ;; Integer/MAX_VALUE - 2, so (nn + 1) <= Integer/MAX_VALUE

(defn- check-edge
  "An edge must name both endpoints, integer endpoints are node ids and ids
   are nonnegative, and a weight must be a finite nonnegative number —
   Dijkstra does not terminate on negative cycles."
  [e ^long i]
  (let [throw! (fn [msg data]
                 (throw (ex-info (str "edge " i ": " msg)
                                 (assoc data :relatum/error (:relatum/error data)
                                        :edge-index i :edge e))))]
    (when (or (nil? (:src e)) (nil? (:dst e)))
      (throw! "needs non-nil :src and :dst" {:relatum/error :missing-endpoint}))
    (when (and (integer? (:src e)) (neg? (:src e)))
      (throw! "integer node values are ids and must be nonnegative"
              {:relatum/error :negative-node :which :src}))
    (when (and (integer? (:dst e)) (neg? (:dst e)))
      (throw! "integer node values are ids and must be nonnegative"
              {:relatum/error :negative-node :which :dst}))
    (when-some [w (:weight e)]
      (when (or (not (number? w))
                (let [d (double w)]
                  (or (Double/isInfinite d) (Double/isNaN d) (neg? d))))
        (throw! ":weight must be a finite nonnegative number"
                {:relatum/error :bad-weight :weight w})))))

(defn- build-csr-w
  "Build a sorted CSR keyed by `key-arr` (one entry per edge). `tgt-arr` holds
   the adjacency target per edge, and `wt-arr` (optional) the matching weights.
   Targets and weights are scattered and sorted together so they stay aligned.
   Returns [offsets targets weights-or-nil]."
  [^longs key-arr ^longs tgt-arr wt-arr ^long n-edges ^long n-nodes]
  (let [off (long-array (unchecked-inc n-nodes))
        tgt (long-array n-edges)
        ow  (when wt-arr (double-array n-edges))]
    (when (and (pos? n-nodes) (pos? n-edges))
      (if wt-arr
        (build-csr-weighted-native! key-arr tgt-arr ^doubles wt-arr off tgt ^doubles ow n-edges n-nodes)
        (build-csr-unweighted-native! key-arr tgt-arr off tgt n-edges n-nodes)))
    [off tgt ow]))

(defn- make-rev-delay [^longs fo ^longs ft ^long nn ^long ne]
  (delay
    (let [ro (long-array (unchecked-inc nn))
          rt (long-array ne)]
      (when (and (pos? nn) (pos? ne))
        (build-rev-csr-native! fo ft ro rt nn ne))
      [ro rt])))

;; ── graph ─────────────────────────────────────────────────────────────
(defn graph
  "Build a graph from a seq of edge maps {:src s :dst d :weight w?}. An
   optional :weight per edge makes it weighted (edges without one default
   to 1.0). Non-integer node values are interned to dense ids in first-seen
   order; integer node values are used as ids and n-nodes is max id + 1."
  [edges]
  (let [edges (vec edges)
        n-edges (count edges)
        _ (dotimes [i n-edges] (check-edge (nth edges i) i))
        numeric? (every? (fn [e] (and (integer? (:src e))
                                      (integer? (:dst e))))
                         edges)]
    (if numeric?
      ;; flatiron semantics: node values are ids, n-nodes = max id + 1
      (do
        (dotimes [i n-edges]
          (let [e (nth edges i)
                sv (:src e)
                dv (:dst e)]
            (when (> sv max-node-id)
              (throw (ex-info (str "edge " i ": integer node id exceeds max supported id " max-node-id)
                              {:relatum/error :node-out-of-range
                               :which :src
                               :node sv
                               :edge-index i
                               :edge e})))
            (when (> dv max-node-id)
              (throw (ex-info (str "edge " i ": integer node id exceeds max supported id " max-node-id)
                              {:relatum/error :node-out-of-range
                               :which :dst
                               :node dv
                               :edge-index i
                               :edge e})))))
        (let [src (long-array n-edges)
              dst (long-array n-edges)
              has-w (volatile! false)
              mx (volatile! 0)]
          (dotimes [i n-edges]
            (let [e (nth edges i)
                  s (long (:src e))
                  d (long (:dst e))]
              (aset src i s)
              (aset dst i d)
              (when (> s @mx) (vreset! mx s))
              (when (> d @mx) (vreset! mx d))
              (when (and (not @has-w) (some? (:weight e)))
                (vreset! has-w true))))
          (let [nn (if (zero? n-edges) 0 (unchecked-inc (long @mx)))
                wts (when @has-w
                      (let [out (double-array n-edges)]
                        (dotimes [i n-edges]
                          (aset out i (double (or (:weight (nth edges i)) 1.0))))
                        out))
                [fo ft fw] (build-csr-w src dst wts n-edges nn)
                rev (make-rev-delay fo ft nn n-edges)]
            (->Graph fo ft rev nn n-edges fw nil nil))))
      ;; dictionary encoding: intern node values to dense ids
      (let [src (long-array n-edges)
            dst (long-array n-edges)
            has-w (volatile! false)
            [node->id ids]
            (loop [i 0 m (transient {}) ids (transient []) next-id 0]
              (if (= i n-edges)
                [(persistent! m) (persistent! ids)]
                (let [e (nth edges i)
                      sv (:src e)
                      dv (:dst e)
                      _ (when (and (not @has-w) (some? (:weight e)))
                          (vreset! has-w true))
                      si (get m sv -1)
                      [m ids next-id si]
                      (if (= si -1)
                        [(assoc! m sv next-id) (conj! ids sv) (unchecked-inc next-id) next-id]
                        [m ids next-id si])
                      di (get m dv -1)
                      [m ids next-id di]
                      (if (= di -1)
                        [(assoc! m dv next-id) (conj! ids dv) (unchecked-inc next-id) next-id]
                        [m ids next-id di])]
                  (aset src i (long si))
                  (aset dst i (long di))
                  (recur (unchecked-inc i) m ids next-id))))
            nn (count ids)
            wts (when @has-w
                  (let [out (double-array n-edges)]
                    (dotimes [i n-edges]
                      (aset out i (double (or (:weight (nth edges i)) 1.0))))
                    out))
            [fo ft fw] (build-csr-w src dst wts n-edges nn)
            rev (make-rev-delay fo ft nn n-edges)]
        (->Graph fo ft rev nn n-edges fw node->id ids)))))

;; ── node access ───────────────────────────────────────────────────────
(defn n-nodes [^Graph g] (.n-nodes g))
(defn n-edges [^Graph g] (.n-edges g))

(defn nodes
  "Every node value in interned order (or [0..n) when ids are integers)."
  [^Graph g]
  (if-some [ids (.ids g)]
    (vec ids)
    (vec (range (.n-nodes g)))))

(defn- node-id
  "Resolve a node value (or an integer id) to its internal id, or nil when
   the node is not in the graph. On interned graphs a lookup by value wins;
   an integer that is not a value falls back to its internal id."
  [^Graph g n]
  (if-some [m (.node->id g)]
    (or (get m n)
        (when (and (integer? n) (<= 0 n) (< n (.n-nodes g)))
          (long n)))
    (when (and (integer? n) (<= 0 n) (< n (.n-nodes g)))
      (long n))))

(defn- decode-id [^Graph g ^long i]
  (if-some [ids (.ids g)]
    (nth ids i)
    i))

(defn degree
  "Out-degree of a node. Accepts the node value or its integer id."
  [^Graph g n]
  (when-some [i (node-id g n)]
    (let [^longs off (.fwd-offsets g)]
      (unchecked-subtract (aget off (unchecked-inc i)) (aget off i)))))

(defn in-degree
  "In-degree of a node. Accepts the node value or its integer id."
  [^Graph g n]
  (when-some [i (node-id g n)]
    (let [[^longs off _] (rev-csr-pair g)]
      (unchecked-subtract (aget off (unchecked-inc i)) (aget off i)))))

(defn- has-edge-native
  [^longs fo ^longs ft ^long u ^long v]
  (native ^:hold-gc [^longs fo ^longs ft ^long u ^long v]
    (loop [lo (aget fo u) hi (dec (aget fo (inc u)))]
      (if (<= lo hi)
        (let [mid (+ lo (unsigned-bit-shift-right (- hi lo) 1))
              mv (aget ft mid)]
          (cond
            (= mv v) true
            (< mv v) (recur (inc mid) hi)
            :else (recur lo (dec mid))))
        false))))

(defn has-edge?
  "True when a directed edge `a -> b` exists in the graph. O(log deg(a)) binary
   search over sorted CSR adjacency."
  [^Graph g a b]
  (if-some [u (node-id g a)]
    (if-some [v (node-id g b)]
      (if (pos? (.n-edges g))
        (has-edge-native (.fwd-offsets g) (.fwd-targets g) (long u) (long v))
        false)
      false)
    false))

(defn neighbors
  "[target weight] pairs along out-edges of a node; targets are decoded to
   node values when the graph interned them."
  [^Graph g n]
  (when-some [i (node-id g n)]
    (let [^longs off (.fwd-offsets g) ^longs tgt (.fwd-targets g)
          ^doubles wts (.weights g)
          ids (.ids g)
          start (aget off i) end (aget off (unchecked-inc i))]
      (loop [j start out (transient [])]
        (if (< j end)
          (let [t (aget tgt j)]
            (recur (unchecked-inc j)
                   (conj! out [(if ids (nth ids t) t)
                               (if wts (aget wts j) 1.0)])))
          (persistent! out))))))

;; ── result rows ───────────────────────────────────────────────────────
(defn- i64-rows
  "Rows of {:node value k v-or-nil} from a long-array of per-node values.
   Entries equal to `missing` become nil."
  [value-name ^longs vals ^long nn ^long missing ^Graph g]
  (let [ids (.ids g)]
    (loop [i 0 out (transient [])]
      (if (< i nn)
        (let [v (aget vals i)]
          (recur (unchecked-inc i)
                 (conj! out {:node (if ids (nth ids i) i)
                             value-name (when (not= v missing) v)})))
        (persistent! out)))))

(defn- f64-rows
  [value-name ^doubles vals ^longs reached ^long nn ^Graph g]
  (let [ids (.ids g)]
    (loop [i 0 out (transient [])]
      (if (< i nn)
        (recur (unchecked-inc i)
               (conj! out {:node (if ids (nth ids i) i)
                           value-name (when (pos? (aget reached i))
                                        (aget vals i))}))
        (persistent! out)))))

(defn- f64-all-rows
  [value-name ^doubles vals ^long nn ^Graph g]
  (let [ids (.ids g)]
    (loop [i 0 out (transient [])]
      (if (< i nn)
        (recur (unchecked-inc i)
               (conj! out {:node (if ids (nth ids i) i)
                           value-name (aget vals i)}))
        (persistent! out)))))

;; ── Native traversal kernels ──────────────────────────────────────────
(defn- bfs-native!
  [^long nn ^longs fo ^longs ft ^longs dist ^longs prev ^boolean track-prev?
   ^long start ^long target]
  (native [^long nn ^longs fo ^longs ft ^longs dist ^longs prev ^boolean track-prev?
           ^long start ^long target]
    (loop [i 0]
      (when (< i nn)
        (aset dist i -1)
        (when track-prev? (aset prev i -1))
        (recur (inc i))))
    (when (and (>= start 0) (< start nn))
      (aset dist start 0)
      (when (not= start target)
        (let [q (long-array nn)]
          (aset q 0 start)
          (loop [qh 0 qt 1]
            (when (< qh qt)
              (let [u (aget q qh)
                    nd (inc (aget dist u))
                    end (aget fo (inc u))
                    next-qt (loop [j (aget fo u) qt qt]
                              (if (< j end)
                                (let [v (aget ft j)]
                                  (if (= -1 (aget dist v))
                                    (do
                                      (aset dist v nd)
                                      (when track-prev? (aset prev v u))
                                      (if (= v target)
                                        -1
                                        (do
                                          (aset q qt v)
                                          (recur (inc j) (inc qt)))))
                                    (recur (inc j) qt)))
                                qt))]
                (when (>= next-qt 0)
                  (recur (inc qh) next-qt))))))))))

(defn- dfs-native!
  [^long nn ^long ne ^longs fo ^longs ft ^longs order ^long start]
  (native [^long nn ^long ne ^longs fo ^longs ft ^longs order ^long start]
    (loop [i 0]
      (when (< i nn)
        (aset order i -1)
        (recur (inc i))))
    (when (and (>= start 0) (< start nn))
      (let [nwords (inc (unsigned-bit-shift-right nn 5))
            visited (long-array nwords)
            stack (long-array (inc ne))]
        (aset stack 0 start)
        (loop [sp 1 cnt 0]
          (when (pos? sp)
            (let [sp1 (dec sp)
                  u (aget stack sp1)
                  uw (unsigned-bit-shift-right u 5)
                  um (bit-shift-left 1 (bit-and u 31))
                  uword (aget visited uw)]
              (if (not (zero? (bit-and uword um)))
                (recur sp1 cnt)
                (do
                  (aset visited uw (bit-or uword um))
                  (aset order u cnt)
                  (let [lo (aget fo u)
                        hi (aget fo (inc u))
                        sp2 (loop [j (dec hi) sp sp1]
                              (if (>= j lo)
                                (let [v (aget ft j)
                                      vw (unsigned-bit-shift-right v 5)
                                      vm (bit-shift-left 1 (bit-and v 31))]
                                  (if (zero? (bit-and (aget visited vw) vm))
                                    (do
                                      (aset stack sp v)
                                      (recur (dec j) (inc sp)))
                                    (recur (dec j) sp)))
                                sp))]
                    (recur sp2 (inc cnt))))))))))))

(defnative heap-push! [hd hn size d node]
  (loop [i size]
    (if (pos? i)
      (let [p (unsigned-bit-shift-right (dec i) 1)
            pd (aget hd p)]
        (if (<= pd d)
          (do
            (aset hd i d)
            (aset hn i node))
          (do
            (aset hd i pd)
            (aset hn i (aget hn p))
            (recur p))))
      (do
        (aset hd 0 d)
        (aset hn 0 node))))
  (inc size))

(defnative heap-sift-down! [hd hn size]
  (when (pos? size)
    (let [d (aget hd size)
          node (aget hn size)]
      (loop [i 0]
        (let [l (inc (bit-shift-left i 1))
              r (inc l)]
          (if (< l size)
            (let [ld (aget hd l)
                  best (if (and (< r size) (< (aget hd r) ld)) r l)
                  bd (aget hd best)]
              (if (< bd d)
                (do
                  (aset hd i bd)
                  (aset hn i (aget hn best))
                  (recur best))
                (do
                  (aset hd i d)
                  (aset hn i node))))
            (do
              (aset hd i d)
              (aset hn i node))))))))

(defn- dijkstra-native!
  [^long nn ^long ne ^longs fo ^longs ft ^doubles wts ^boolean weighted?
   ^doubles dist ^longs reached ^longs prev ^boolean track-prev? ^long start ^long target ^double inf]
  (native [^long nn ^long ne ^longs fo ^longs ft ^doubles wts ^boolean weighted?
           ^doubles dist ^longs reached ^longs prev ^boolean track-prev? ^long start ^long target ^double inf]
    (loop [i 0]
      (when (< i nn)
        (aset dist i inf)
        (aset reached i 0)
        (when track-prev? (aset prev i -1))
        (recur (inc i))))
    (when (and (>= start 0) (< start nn))
      (aset dist start 0.0)
      (aset reached start 1)
      (when (not= start target)
        (let [nwords (inc (unsigned-bit-shift-right nn 5))
              visited (long-array nwords)
              hcap (inc ne)
              hd (double-array hcap)
              hn (long-array hcap)]
          (aset hd 0 0.0)
          (aset hn 0 start)
          (loop [hsize 1]
            (when (pos? hsize)
              (let [d (aget hd 0)
                    u (aget hn 0)
                    hsize1 (dec hsize)]
                (heap-sift-down! hd hn hsize1)
                (let [uw (unsigned-bit-shift-right u 5)
                      um (bit-shift-left 1 (bit-and u 31))
                      uword (aget visited uw)]
                  (if (not (zero? (bit-and uword um)))
                    (recur hsize1)
                    (do
                      (aset visited uw (bit-or uword um))
                      (when (not= u target)
                        (let [end (aget fo (inc u))
                              hsize2 (loop [j (aget fo u) hs hsize1]
                                       (if (< j end)
                                         (let [v (aget ft j)
                                               w (if weighted? (aget wts j) 1.0)
                                               nd (+ d w)]
                                           (if (or (zero? (aget reached v)) (< nd (aget dist v)))
                                             (do
                                               (aset reached v 1)
                                               (aset dist v nd)
                                               (when track-prev? (aset prev v u))
                                               (recur (inc j) (heap-push! hd hn hs nd v)))
                                             (recur (inc j) hs)))
                                         hs))]
                          (recur hsize2))))))))))))))

;; ── Traversal ──────────────────────────────────────────────────────────
(defn bfs
  "Breadth-first search from `start` (node value or id). Returns a seq of
   {:node n :distance hops}; unreachable nodes have nil distance."
  [^Graph g start]
  (let [nn (.n-nodes g)
        dist (long-array nn)]
    (when (pos? nn)
      (let [s (long (or (node-id g start) -1))]
        (bfs-native! nn (.fwd-offsets g) (.fwd-targets g) dist dummy-longs false s -1)))
    (i64-rows :distance dist nn -1 g)))

(defn dfs
  "Iterative depth-first search from `start`. Returns a seq of {:node n
   :order i} giving the preorder visitation index of each reachable node;
   unvisited nodes are nil."
  [^Graph g start]
  (let [nn (.n-nodes g)
        order (long-array nn)]
    (when (pos? nn)
      (let [s (long (or (node-id g start) -1))]
        (dfs-native! nn (.n-edges g) (.fwd-offsets g) (.fwd-targets g) order s)))
    (i64-rows :order order nn -1 g)))

;; ── Dijkstra ───────────────────────────────────────────────────────────
(defn dijkstra
  "Single-source shortest paths from `start` over edge weights. Edges without
   weights count as weight 1.0. Returns a seq of {:node n :distance d};
   unreachable nodes have nil distance."
  [^Graph g start]
  (let [nn (.n-nodes g)
        dist (double-array nn)
        reached (long-array nn)]
    (when (pos? nn)
      (let [s (long (or (node-id g start) -1))
            wts (.weights g)]
        (dijkstra-native! nn (.n-edges g) (.fwd-offsets g) (.fwd-targets g)
                          (or wts dummy-doubles) (boolean wts)
                          dist reached dummy-longs false s -1 Double/POSITIVE_INFINITY)))
    (f64-rows :distance dist reached nn g)))

;; ── shortest-path ──────────────────────────────────────────────────────
(defn- rebuild-path
  "Walk prev back from `to`, decoding ids into node values."
  [^Graph g ^longs prev ^long to]
  (loop [v to acc ()]
    (if (== v -1)
      (vec acc)
      (recur (aget prev v) (conj acc (decode-id g v))))))

(defn shortest-path
  "Fewest-hops (unweighted) or cheapest (weighted, when any edge carries a
   :weight) path from `a` to `b`, as {:path [nodes...] :distance d}.
   `:distance` is always a double. Returns nil when there is no path.
   `a` and `b` accept node values or ids."
  [^Graph g a b]
  (when-some [from (node-id g a)]
    (when-some [to (node-id g b)]
      (if (== (long from) (long to))
        {:path [(decode-id g (long from))] :distance 0.0}
        (let [nn (.n-nodes g)
              wts (.weights g)]
          (if wts
            (let [dist (double-array nn)
                  reached (long-array nn)
                  prev (long-array nn)]
              (dijkstra-native! nn (.n-edges g) (.fwd-offsets g) (.fwd-targets g)
                                wts true dist reached prev true (long from) (long to)
                                Double/POSITIVE_INFINITY)
              (when (pos? (aget reached to))
                {:path (rebuild-path g prev to)
                 :distance (aget dist to)}))
            (let [dist (long-array nn)
                  prev (long-array nn)]
              (bfs-native! nn (.fwd-offsets g) (.fwd-targets g)
                           dist prev true (long from) (long to))
              (when (not= -1 (aget dist to))
                {:path (rebuild-path g prev to)
                 :distance (double (aget dist to))}))))))))

;; ── PageRank ───────────────────────────────────────────────────────────
(defnative pr-step! [nn ro rt inv-deg contrib src dst damping inv-n]
  (let [ds (loop [u 0 acc 0.0]
             (if (< u nn)
               (let [id (aget inv-deg u)
                     ru (aget src u)]
                 (if (zero? id)
                   (do
                     (aset contrib u 0.0)
                     (recur (inc u) (+ acc ru)))
                   (do
                     (aset contrib u (* ru id))
                     (recur (inc u) acc))))
               acc))
        base (+ (* (- 1.0 damping) inv-n) (* damping (* ds inv-n)))]
    (loop [v 0 diff 0.0]
      (if (< v nn)
        (let [end (aget ro (inc v))
              sum (loop [j (aget ro v) s 0.0]
                    (if (< j end)
                      (recur (inc j) (+ s (aget contrib (aget rt j))))
                      s))
              nv (+ base (* damping sum))
              d (- nv (aget src v))
              ad (if (neg? d) (- d) d)]
          (aset dst v nv)
          (recur (inc v) (+ diff ad)))
        diff))))

(defn- pagerank-native!
  "Run PageRank power iterations over CSR arrays in a Jolt native region."
  [^long nn ^longs fo ^longs ro ^longs rt ^doubles rank
   ^double damping ^long iters ^double tol]
  (native [^long nn ^longs fo ^longs ro ^longs rt ^doubles rank
           ^double damping ^long iters ^double tol]
    (let [inv-n (/ 1.0 (double nn))
          inv-deg (double-array nn)
          contrib (double-array nn)
          rank2 (double-array nn)]
      (loop [i 0]
        (when (< i nn)
          (let [od (- (aget fo (inc i)) (aget fo i))]
            (aset inv-deg i (if (pos? od) (/ 1.0 (double od)) 0.0))
            (aset rank i inv-n))
          (recur (inc i))))
      (let [done-iters
            (loop [iter 0]
              (if (< iter iters)
                (let [diff (if (zero? (bit-and iter 1))
                             (pr-step! nn ro rt inv-deg contrib rank rank2 damping inv-n)
                             (pr-step! nn ro rt inv-deg contrib rank2 rank damping inv-n))]
                  (if (and (> tol 0.0) (< diff tol))
                    (inc iter)
                    (recur (inc iter))))
                iter))]
        (when (not (zero? (bit-and done-iters 1)))
          (loop [i 0]
            (when (< i nn)
              (aset rank i (aget rank2 i))
              (recur (inc i)))))))))

(defn pagerank
  "flatiron's PageRank: damping, iters, and optional convergence tolerance :tol
   (L1 residual; 0.0 runs the full `iters`). Returns rows of {:node n :rank r}
   whose ranks sum to ~1.0."
  [^Graph g & {:keys [damping iters tol] :or {damping 0.85 iters 20 tol 0.0}}]
  (let [nn (.n-nodes g)
        rank (double-array nn)]
    (when (pos? nn)
      (let [[^longs ro ^longs rt] (rev-csr-pair g)]
        (pagerank-native! nn (.fwd-offsets g) ro rt rank
                          (double damping) (long iters) (double tol))))
    (f64-all-rows :rank rank nn g)))

(defn page-rank
  "PageRank with positional arguments, matching flatiron's README:
     (page-rank graph)             ;; 20 iterations, damping 0.85
     (page-rank graph iters)
     (page-rank graph iters damping)"
  ([g] (pagerank g))
  ([g iters] (pagerank g :iters iters))
  ([g iters damping] (pagerank g :iters iters :damping damping)))

;; ── connected components ───────────────────────────────────────────────
(defnative cc-flood-dir! [off tgt label q u s qt]
  (let [end (aget off (inc u))]
    (loop [j (aget off u) qt qt]
      (if (< j end)
        (let [v (aget tgt j)]
          (if (= -1 (aget label v))
            (do
              (aset label v s)
              (aset q qt v)
              (recur (inc j) (inc qt)))
            (recur (inc j) qt)))
        qt))))

(defn- connected-components-native!
  [^long nn ^longs fo ^longs ft ^longs ro ^longs rt ^longs label]
  (native [^long nn ^longs fo ^longs ft ^longs ro ^longs rt ^longs label]
    (loop [i 0]
      (when (< i nn)
        (aset label i -1)
        (recur (inc i))))
    (let [q (long-array nn)]
      (loop [s 0]
        (when (< s nn)
          (when (= -1 (aget label s))
            (aset label s s)
            (aset q 0 s)
            (loop [qh 0 qt 1]
              (when (< qh qt)
                (let [u (aget q qh)
                      qt1 (cc-flood-dir! fo ft label q u s qt)
                      qt2 (cc-flood-dir! ro rt label q u s qt1)]
                  (recur (inc qh) qt2)))))
          (recur (inc s)))))))

(defn connected-components
  "The undirected components of the graph, via native BFS flood fill over
   forward and reverse adjacency: O(V+E), one traversal per component. Returns
   rows of {:node n :component rep} where rep is the smallest node id in the
   component, decoded to its value."
  [^Graph g]
  (let [nn (.n-nodes g)
        label (long-array nn)]
    (when (pos? nn)
      (let [[^longs ro ^longs rt] (rev-csr-pair g)]
        (connected-components-native! nn (.fwd-offsets g) (.fwd-targets g) ro rt label)))
    (let [ids (.ids g)]
      (loop [i 0 out (transient [])]
        (if (< i nn)
          (let [rep (aget label i)]
            (recur (unchecked-inc i)
                   (conj! out {:node (if ids (nth ids i) i)
                               :component (if ids (nth ids rep) rep)})))
          (persistent! out))))))

;; ── topological sort (Kahn's algorithm) ───────────────────────────────
(defn- topsort-native!
  [^long nn ^longs fo ^longs ft ^longs ro ^longs order]
  (native [^long nn ^longs fo ^longs ft ^longs ro ^longs order]
    (let [in-deg (long-array nn)
          q (long-array nn)
          qt0 (loop [i 0 qt 0]
                (if (< i nn)
                  (let [d (- (aget ro (inc i)) (aget ro i))]
                    (aset in-deg i d)
                    (if (zero? d)
                      (do
                        (aset q qt i)
                        (recur (inc i) (inc qt)))
                      (recur (inc i) qt)))
                  qt))]
      (loop [qh 0 qt qt0 cnt 0]
        (if (< qh qt)
          (let [u (aget q qh)
                _ (aset order cnt u)
                end (aget fo (inc u))
                qt1 (loop [j (aget fo u) qt qt]
                      (if (< j end)
                        (let [v (aget ft j)
                              nd (dec (aget in-deg v))]
                          (aset in-deg v nd)
                          (if (zero? nd)
                            (do
                              (aset q qt v)
                              (recur (inc j) (inc qt)))
                            (recur (inc j) qt)))
                        qt))]
            (recur (inc qh) qt1 (inc cnt)))
          cnt)))))

(defn topsort
  "Topological ordering of a DAG via Kahn's algorithm in O(V+E). Returns rows
   of {:node n :order i} in topological order (0..V-1). Throws ex-info with
   {:relatum/error :graph-cycle :remaining k} when the graph contains a cycle."
  [^Graph g]
  (let [nn (.n-nodes g)]
    (if (zero? nn)
      []
      (let [[^longs ro _] (rev-csr-pair g)
            order (long-array nn)
            cnt (topsort-native! nn (.fwd-offsets g) (.fwd-targets g) ro order)]
        (when (< cnt nn)
          (throw (ex-info (str "Graph contains a cycle (" (- nn cnt) " of " nn " nodes unordered)")
                          {:relatum/error :graph-cycle :remaining (- nn cnt)})))
        (let [ids (.ids g)]
          (loop [i 0 out (transient [])]
            (if (< i nn)
              (let [u (aget order i)]
                (recur (unchecked-inc i)
                       (conj! out {:node (if ids (nth ids u) u) :order i})))
              (persistent! out))))))))

;; ── Louvain community detection ───────────────────────────────────────
(defnative louvain-scan-dir! [off tgt comm k-in touched v nt]
  (let [end (aget off (inc v))]
    (loop [j (aget off v) nt nt]
      (if (< j end)
        (let [u (aget tgt j)]
          (if (= u v)
            (recur (inc j) nt)
            (let [c (aget comm u)
                  cur (aget k-in c)]
              (aset k-in c (inc cur))
              (if (zero? cur)
                (do
                  (aset touched nt c)
                  (recur (inc j) (inc nt)))
                (recur (inc j) nt)))))
        nt))))

(defn- louvain-native!
  [^long nn ^long ne ^longs fo ^longs ft ^longs ro ^longs rt ^longs comm ^long max-iters]
  (native [^long nn ^long ne ^longs fo ^longs ft ^longs ro ^longs rt ^longs comm ^long max-iters]
    (let [deg (long-array nn)
          comm-tot (long-array nn)
          comm-cnt (long-array nn)
          free-stk (long-array nn)
          ft-box (long-array 1)
          k-in (long-array nn)
          touched (long-array nn)
          two-m (if (pos? ne) (double (* 2 ne)) 1.0)
          inv-2m (/ 1.0 two-m)
          inv-2m2 (* inv-2m inv-2m)]
      (aset ft-box 0 0)
      (loop [i 0]
        (when (< i nn)
          (let [d (+ (- (aget fo (inc i)) (aget fo i))
                     (- (aget ro (inc i)) (aget ro i)))]
            (aset comm i i)
            (aset deg i d)
            (aset comm-tot i d)
            (aset comm-cnt i 1))
          (recur (inc i))))
      (loop [iter 0]
        (when (< iter max-iters)
          (let [moved
                (loop [v 0 moved false]
                  (if (< v nn)
                    (let [old-c (aget comm v)
                          kv-l (aget deg v)
                          kv (double kv-l)
                          nt1 (louvain-scan-dir! fo ft comm k-in touched v 0)
                          nt (louvain-scan-dir! ro rt comm k-in touched v nt1)
                          k-old (double (aget k-in old-c))
                          tot-old-wo (double (- (aget comm-tot old-c) kv-l))
                          ft-cur (aget ft-box 0)
                          can-leave? (and (> (aget comm-cnt old-c) 1) (pos? ft-cur))
                          empty-gain (if can-leave?
                                       (- (* (- 0.0 k-old) inv-2m)
                                          (* kv (* (- 0.0 tot-old-wo) inv-2m2)))
                                       0.0)
                          use-empty? (and can-leave? (> empty-gain 1.0e-12))
                          init-c (if use-empty? -1 old-c)
                          init-g (if use-empty? empty-gain 1.0e-12)
                          best-c (loop [t 0 bc init-c bg init-g]
                                   (if (< t nt)
                                     (let [c (aget touched t)]
                                       (if (= c old-c)
                                         (recur (inc t) bc bg)
                                         (let [gain (- (* (- (double (aget k-in c)) k-old) inv-2m)
                                                       (* kv (* (- (double (aget comm-tot c)) tot-old-wo) inv-2m2)))]
                                           (if (> gain bg)
                                             (recur (inc t) c gain)
                                             (recur (inc t) bc bg)))))
                                     bc))]
                      (loop [t 0]
                        (when (< t nt)
                          (aset k-in (aget touched t) 0)
                          (recur (inc t))))
                      (if (not= best-c old-c)
                        (let [target-c (if (= best-c -1)
                                         (let [nft (dec (aget ft-box 0))
                                               ec (aget free-stk nft)]
                                           (aset ft-box 0 nft)
                                           ec)
                                         best-c)
                              old-cnt (dec (aget comm-cnt old-c))]
                          (aset comm-cnt old-c old-cnt)
                          (when (zero? old-cnt)
                            (let [ft-now (aget ft-box 0)]
                              (aset free-stk ft-now old-c)
                              (aset ft-box 0 (inc ft-now))))
                          (aset comm-cnt target-c (inc (aget comm-cnt target-c)))
                          (aset comm-tot old-c (- (aget comm-tot old-c) kv-l))
                          (aset comm-tot target-c (+ (aget comm-tot target-c) kv-l))
                          (aset comm v target-c)
                          (recur (inc v) true))
                        (recur (inc v) moved)))
                    moved))]
            (when moved
              (recur (inc iter))))))
      ;; Normalize community ids to 0..k-1 in first-seen order
      (let [remap (long-array nn)]
        (loop [i 0]
          (when (< i nn)
            (aset remap i -1)
            (recur (inc i))))
        (loop [i 0 next-c 0]
          (when (< i nn)
            (let [c (aget comm i)
                  rc (aget remap c)]
              (if (< rc 0)
                (do
                  (aset remap c next-c)
                  (aset comm i next-c)
                  (recur (inc i) (inc next-c)))
                (do
                  (aset comm i rc)
                  (recur (inc i) next-c))))))))))

(defn louvain
  "Modularity-based community detection (Louvain pass 1 over undirected view).
   Returns rows of {:node n :community c} with normalized 0-based community ids."
  [^Graph g & {:keys [max-iters] :or {max-iters 50}}]
  (let [nn (.n-nodes g)
        comm (long-array nn)]
    (when (pos? nn)
      (let [[^longs ro ^longs rt] (rev-csr-pair g)]
        (louvain-native! nn (.n-edges g) (.fwd-offsets g) (.fwd-targets g)
                         ro rt comm (long max-iters))))
    (i64-rows :community comm nn -1 g)))

;; ── Local clustering coefficient ──────────────────────────────────────
(defnative collect-undir-nbrs! [off tgt in-nbr nbrs v deg]
  (let [end (aget off (inc v))]
    (loop [j (aget off v) deg deg]
      (if (< j end)
        (let [u (aget tgt j)]
          (if (and (not= u v) (zero? (aget in-nbr u)))
            (do
              (aset in-nbr u 1)
              (aset nbrs deg u)
              (recur (inc j) (inc deg)))
            (recur (inc j) deg)))
        deg))))

(defnative count-nbr-edges! [off tgt in-nbr seen u epoch tri]
  (let [end (aget off (inc u))]
    (loop [j (aget off u) tri tri]
      (if (< j end)
        (let [w (aget tgt j)]
          (if (and (> w u) (= 1 (aget in-nbr w)) (not= (aget seen w) epoch))
            (do
              (aset seen w epoch)
              (recur (inc j) (inc tri)))
            (recur (inc j) tri)))
        tri))))

(defn- clustering-coeff-native!
  [^long nn ^longs fo ^longs ft ^longs ro ^longs rt ^doubles lcc]
  (native [^long nn ^longs fo ^longs ft ^longs ro ^longs rt ^doubles lcc]
    (let [nbrs (long-array nn)
          in-nbr (long-array nn)
          seen (long-array nn)]
      (loop [v 0 epoch 0]
        (when (< v nn)
          (let [deg1 (collect-undir-nbrs! fo ft in-nbr nbrs v 0)
                deg (collect-undir-nbrs! ro rt in-nbr nbrs v deg1)]
            (if (< deg 2)
              (do
                (aset lcc v 0.0)
                (loop [i 0]
                  (when (< i deg)
                    (aset in-nbr (aget nbrs i) 0)
                    (recur (inc i))))
                (recur (inc v) epoch))
              (let [next-ep
                    (loop [i 0 ep epoch tri 0]
                      (if (< i deg)
                        (let [u (aget nbrs i)
                              ep1 (inc ep)
                              tri1 (count-nbr-edges! fo ft in-nbr seen u ep1 tri)
                              tri2 (count-nbr-edges! ro rt in-nbr seen u ep1 tri1)]
                          (recur (inc i) ep1 tri2))
                        (do
                          (aset lcc v (/ (double (* 2 tri)) (double (* deg (dec deg)))))
                          ep)))]
                (loop [i 0]
                  (when (< i deg)
                    (aset in-nbr (aget nbrs i) 0)
                    (recur (inc i))))
                (recur (inc v) next-ep)))))))))

(defn clustering-coefficient
  "Undirected local clustering coefficient for each node in [0.0, 1.0].
   Returns rows of {:node n :coefficient c}."
  [^Graph g]
  (let [nn (.n-nodes g)
        lcc (double-array nn)]
    (when (pos? nn)
      (let [[^longs ro ^longs rt] (rev-csr-pair g)]
        (clustering-coeff-native! nn (.fwd-offsets g) (.fwd-targets g) ro rt lcc)))
    (f64-all-rows :coefficient lcc nn g)))

;; ── Brandes betweenness centrality ────────────────────────────────────
(defnative brandes-bfs-dir! [off tgt dist sigma pred-off seen q v dv sv epoch qt]
  (let [end (aget off (inc v))
        nd (inc dv)]
    (loop [j (aget off v) qt qt]
      (if (< j end)
        (let [w (aget tgt j)]
          (if (= (aget seen w) epoch)
            (recur (inc j) qt)
            (let [dw (aget dist w)
                  qt1 (if (< dw 0)
                        (do
                          (aset dist w nd)
                          (aset q qt w)
                          (inc qt))
                        qt)]
              (when (= (aget dist w) nd)
                (aset seen w epoch)
                (aset sigma w (+ (aget sigma w) sv))
                (aset pred-off (inc w) (inc (aget pred-off (inc w)))))
              (recur (inc j) qt1))))
        qt))))

(defnative brandes-fill-dir! [off tgt dist pred-data pred-cur seen v dv epoch]
  (let [end (aget off (inc v))
        nd (inc dv)]
    (loop [j (aget off v)]
      (when (< j end)
        (let [w (aget tgt j)]
          (when (and (= (aget dist w) nd) (not= (aget seen w) epoch))
            (aset seen w epoch)
            (let [p (aget pred-cur w)]
              (aset pred-data p v)
              (aset pred-cur w (inc p)))))
        (recur (inc j))))))

(defn- betweenness-native!
  [^long nn ^long ne ^longs fo ^longs ft ^longs ro ^longs rt ^doubles cb ^long sample]
  (native [^long nn ^long ne ^longs fo ^longs ft ^longs ro ^longs rt ^doubles cb ^long sample]
    (let [n-sources (if (and (pos? sample) (< sample nn)) sample nn)
          sigma (double-array nn)
          delta (double-array nn)
          layer-scale (double-array nn)
          dist (long-array nn)
          q (long-array nn)
          m-cap (let [m2 (* 2 ne)] (if (pos? m2) m2 1))
          pred-data (long-array m-cap)
          pred-off (long-array (inc nn))
          pred-cur (long-array nn)
          seen (long-array nn)]
      (loop [i 0]
        (when (< i nn)
          (aset cb i 0.0)
          (recur (inc i))))
      (loop [si 0 ep-base 0]
        (when (< si n-sources)
          (let [s (if (< n-sources nn) (quot (* si nn) n-sources) si)]
            (loop [i 0]
              (when (< i nn)
                (aset sigma i 0.0)
                (aset delta i 0.0)
                (aset layer-scale i 1.0)
                (aset dist i -1)
                (aset pred-off i 0)
                (recur (inc i))))
            (aset pred-off nn 0)
            (aset sigma s 1.0)
            (aset dist s 0)
            (aset q 0 s)
            ;; Pass 1: layer-by-layer BFS discovery, normalized sigma, predecessor counts
            (let [ep1
                  (loop [layer-start 0 qt 1 d 0 ep ep-base]
                    (if (< layer-start qt)
                      (let [max-s (loop [idx layer-start ms 0.0]
                                    (if (< idx qt)
                                      (let [sv (aget sigma (aget q idx))]
                                        (recur (inc idx) (if (> sv ms) sv ms)))
                                      ms))]
                        (if (> max-s 1.0e150)
                          (do
                            (aset layer-scale d max-s)
                            (loop [idx layer-start]
                              (when (< idx qt)
                                (let [u (aget q idx)]
                                  (aset sigma u (/ (aget sigma u) max-s)))
                                (recur (inc idx)))))
                          (aset layer-scale d 1.0))
                        (let [next-qt
                              (loop [qh layer-start cur-qt qt]
                                (if (< qh qt)
                                  (let [v (aget q qh)
                                        dv (aget dist v)
                                        sv (aget sigma v)
                                        ep-next (+ ep (inc (- qh layer-start)))
                                        qt1 (brandes-bfs-dir! fo ft dist sigma pred-off seen q v dv sv ep-next cur-qt)
                                        qt2 (brandes-bfs-dir! ro rt dist sigma pred-off seen q v dv sv ep-next qt1)]
                                    (recur (inc qh) qt2))
                                  cur-qt))]
                          (recur qt next-qt (inc d) (+ ep (- qt layer-start)))))
                      (let [sp qt]
                        ;; Prefix sum pred-off -> pred-cur
                        (loop [i 1]
                          (when (<= i nn)
                            (aset pred-off i (+ (aget pred-off i) (aget pred-off (dec i))))
                            (recur (inc i))))
                        (loop [i 0]
                          (when (< i nn)
                            (aset pred-cur i (aget pred-off i))
                            (recur (inc i))))
                        ;; Pass 2: fill pred-data
                        (let [ep2 (loop [k 0 ep-f ep]
                                    (if (< k sp)
                                      (let [v (aget q k)
                                            dv (aget dist v)
                                            ep-n (inc ep-f)]
                                        (brandes-fill-dir! fo ft dist pred-data pred-cur seen v dv ep-n)
                                        (brandes-fill-dir! ro rt dist pred-data pred-cur seen v dv ep-n)
                                        (recur (inc k) ep-n))
                                      ep-f))]
                          ;; Back-propagation of dependencies
                          (loop [k (dec sp)]
                            (when (>= k 0)
                              (let [w (aget q k)
                                    sw (aget sigma w)
                                    dw (aget delta w)
                                    denom (* sw (aget layer-scale (aget dist w)))
                                    pe (aget pred-off (inc w))]
                                (when (> denom 0.0)
                                  (let [coeff (/ (+ 1.0 dw) denom)]
                                    (loop [pi (aget pred-off w)]
                                      (when (< pi pe)
                                        (let [v (aget pred-data pi)]
                                          (aset delta v (+ (aget delta v) (* (aget sigma v) coeff))))
                                        (recur (inc pi))))))
                                (when (not= w s)
                                  (aset cb w (+ (aget cb w) dw))))
                              (recur (dec k))))
                          ep2))))]
              (recur (inc si) ep1)))))
      ;; Undirected normalization (and sample scaling)
      (let [scale (if (< n-sources nn)
                    (* 0.5 (/ (double nn) (double n-sources)))
                    0.5)]
        (loop [i 0]
          (when (< i nn)
            (aset cb i (* (aget cb i) scale))
            (recur (inc i))))))))

(defn betweenness
  "Undirected Brandes betweenness centrality. Exact O(V*E) by default; pass
   `:sample k` (with 0 < k < V) for sampled O(k*E) approximation. Returns rows
   of {:node n :centrality c}."
  [^Graph g & {:keys [sample] :or {sample 0}}]
  (let [nn (.n-nodes g)
        cb (double-array nn)]
    (when (pos? nn)
      (let [[^longs ro ^longs rt] (rev-csr-pair g)]
        (betweenness-native! nn (.n-edges g) (.fwd-offsets g) (.fwd-targets g)
                             ro rt cb (long sample))))
    (f64-all-rows :centrality cb nn g)))

;; ── Closeness centrality ──────────────────────────────────────────────
(defnative closeness-bfs-dir! [off tgt dist q u nd qt]
  (let [end (aget off (inc u))]
    (loop [j (aget off u) qt qt]
      (if (< j end)
        (let [w (aget tgt j)]
          (if (< (aget dist w) 0)
            (do
              (aset dist w nd)
              (aset q qt w)
              (recur (inc j) (inc qt)))
            (recur (inc j) qt)))
        qt))))

(defn- closeness-native!
  [^long nn ^longs fo ^longs ft ^longs ro ^longs rt ^doubles cc ^long sample]
  (native [^long nn ^longs fo ^longs ft ^longs ro ^longs rt ^doubles cc ^long sample]
    (let [n-sources (if (and (pos? sample) (< sample nn)) sample nn)
          sampled? (< n-sources nn)
          aux-len (if sampled? nn 1)
          is-pivot (long-array aux-len)
          acc-dist (long-array aux-len)
          acc-reach (long-array aux-len)
          dist (long-array nn)
          q (long-array nn)]
      (loop [i 0]
        (when (< i nn)
          (aset cc i 0.0)
          (recur (inc i))))
      (loop [si 0]
        (when (< si n-sources)
          (let [s (if sampled? (quot (* si nn) n-sources) si)]
            (when sampled?
              (aset is-pivot s 1))
            (loop [i 0]
              (when (< i nn)
                (aset dist i -1)
                (recur (inc i))))
            (aset dist s 0)
            (aset q 0 s)
            (let [qt-final (loop [qh 0 qt 1]
                             (if (< qh qt)
                               (let [u (aget q qh)
                                     nd (inc (aget dist u))
                                     qt1 (closeness-bfs-dir! fo ft dist q u nd qt)
                                     qt2 (closeness-bfs-dir! ro rt dist q u nd qt1)]
                                 (recur (inc qh) qt2))
                               qt))
                  reach (dec qt-final)
                  sum-d (loop [k 1 sd 0]
                          (if (< k qt-final)
                            (let [u (aget q k)
                                  du (aget dist u)]
                              (when sampled?
                                (aset acc-dist u (+ (aget acc-dist u) du))
                                (aset acc-reach u (inc (aget acc-reach u))))
                              (recur (inc k) (+ sd du)))
                            sd))]
              (when (and (> nn 1) (pos? reach) (pos? sum-d))
                (aset cc s (* (/ (double reach) (double (dec nn)))
                              (/ (double reach) (double sum-d)))))))
          (recur (inc si))))
      (when sampled?
        (loop [i 0]
          (when (< i nn)
            (when (zero? (aget is-pivot i))
              (let [r (aget acc-reach i)
                    d (aget acc-dist i)]
                (when (and (pos? r) (pos? d))
                  (aset cc i (* (/ (double r) (double n-sources))
                                (/ (double r) (double d)))))))
            (recur (inc i))))))))

(defn closeness
  "Undirected Wasserman-Faust closeness centrality:
   (reach / (V - 1)) * (reach / sum(dist)) per node (0.0 for isolated nodes).
   Pass `:sample k` (with 0 < k < V) for Eppstein-Wang pivot approximation
   over k evenly distributed pivots. Returns rows of {:node n :centrality c}."
  [^Graph g & {:keys [sample] :or {sample 0}}]
  (let [nn (.n-nodes g)
        cc (double-array nn)]
    (when (pos? nn)
      (let [[^longs ro ^longs rt] (rev-csr-pair g)]
        (closeness-native! nn (.fwd-offsets g) (.fwd-targets g) ro rt cc (long sample))))
    (f64-all-rows :centrality cc nn g)))

;; ── Minimum spanning tree / forest (Kruskal) ──────────────────────────
(defnative uf-find! [parent x]
  (loop [cur x]
    (let [p (aget parent cur)]
      (if (= p cur)
        cur
        (let [gp (aget parent p)]
          (aset parent cur gp)
          (recur gp))))))

(defnative mst-sift-down! [ord ew root n]
  (let [idx (aget ord root)
        w (aget ew idx)]
    (loop [i root]
      (let [l (inc (bit-shift-left i 1))
            r (inc l)]
        (if (< l n)
          (let [li (aget ord l)
                lw (aget ew li)
                best (if (< r n)
                       (let [ri (aget ord r)
                             rw (aget ew ri)]
                         (if (or (> rw lw) (and (= rw lw) (> ri li))) r l))
                       l)
                bi (aget ord best)
                bw (aget ew bi)]
            (if (or (> bw w) (and (= bw w) (> bi idx)))
              (do
                (aset ord i bi)
                (recur best))
              (aset ord i idx)))
          (aset ord i idx))))))

(defn- mst-native!
  [^long nn ^long ne ^longs fo ^longs ft ^doubles wts ^boolean weighted?
   ^longs out-src ^longs out-dst ^doubles out-w]
  (native [^long nn ^long ne ^longs fo ^longs ft ^doubles wts ^boolean weighted?
           ^longs out-src ^longs out-dst ^doubles out-w]
    (let [ecap (if (pos? ne) ne 1)
          esrc (long-array ecap)
          edst (long-array ecap)
          ew (double-array ecap)
          ord (long-array ecap)
          m (loop [u 0 ei 0]
              (if (< u nn)
                (let [end (aget fo (inc u))
                      ei1 (loop [j (aget fo u) ei ei]
                            (if (< j end)
                              (let [v (aget ft j)]
                                (if (= u v)
                                  (recur (inc j) ei)
                                  (do
                                    (aset esrc ei u)
                                    (aset edst ei v)
                                    (aset ew ei (if weighted? (aget wts j) 1.0))
                                    (aset ord ei ei)
                                    (recur (inc j) (inc ei)))))
                              ei))]
                  (recur (inc u) ei1))
                ei))]
      ;; Sort edge indices by (weight, original-index) via in-place heapsort
      (when (> m 1)
        (loop [k (dec (unsigned-bit-shift-right m 1))]
          (when (>= k 0)
            (mst-sift-down! ord ew k m)
            (recur (dec k))))
        (loop [end (dec m)]
          (when (pos? end)
            (let [top (aget ord 0)]
              (aset ord 0 (aget ord end))
              (aset ord end top))
            (mst-sift-down! ord ew 0 end)
            (recur (dec end)))))
      ;; Union-find Kruskal scan
      (let [parent (long-array nn)
            rk (long-array nn)
            max-mst (dec nn)]
        (loop [i 0]
          (when (< i nn)
            (aset parent i i)
            (recur (inc i))))
        (loop [i 0 cnt 0]
          (if (and (< i m) (< cnt max-mst))
            (let [e (aget ord i)
                  u (aget esrc e)
                  v (aget edst e)
                  ra (uf-find! parent u)
                  rb (uf-find! parent v)]
              (if (= ra rb)
                (recur (inc i) cnt)
                (do
                  (let [rka (aget rk ra)
                        rkb (aget rk rb)]
                    (cond
                      (< rka rkb) (aset parent ra rb)
                      (> rka rkb) (aset parent rb ra)
                      :else (do (aset parent rb ra) (aset rk ra (inc rka)))))
                  (aset out-src cnt u)
                  (aset out-dst cnt v)
                  (aset out-w cnt (aget ew e))
                  (recur (inc i) (inc cnt)))))
            cnt))))))

(defn mst
  "Minimum spanning tree (or forest if disconnected) via Kruskal's algorithm
   in a native region. Unweighted edges have weight 1.0. Returns rows of
   {:src a :dst b :weight w} in ascending weight order."
  [^Graph g]
  (let [nn (.n-nodes g)]
    (if (<= nn 1)
      []
      (let [max-e (dec nn)
            out-src (long-array max-e)
            out-dst (long-array max-e)
            out-w (double-array max-e)
            wts (.weights g)
            cnt (mst-native! nn (.n-edges g) (.fwd-offsets g) (.fwd-targets g)
                             (or wts dummy-doubles) (boolean wts)
                             out-src out-dst out-w)
            ids (.ids g)]
        (loop [i 0 out (transient [])]
          (if (< i cnt)
            (let [u (aget out-src i)
                  v (aget out-dst i)]
              (recur (unchecked-inc i)
                     (conj! out {:src (if ids (nth ids u) u)
                                 :dst (if ids (nth ids v) v)
                                 :weight (aget out-w i)})))
            (persistent! out)))))))

;; ── Triangles via degree-oriented Leapfrog TrieJoin (O(E^{3/2})) ──────
(defnative count-undir-deg-dir! [off tgt seen u epoch d]
  (let [end (aget off (inc u))]
    (loop [j (aget off u) d d]
      (if (< j end)
        (let [v (aget tgt j)]
          (if (and (not= v u) (not= (aget seen v) epoch))
            (do
              (aset seen v epoch)
              (recur (inc j) (inc d)))
            (recur (inc j) d)))
        d))))

(defnative count-orient-dir! [off tgt udeg seen u du epoch d]
  (let [end (aget off (inc u))]
    (loop [j (aget off u) d d]
      (if (< j end)
        (let [v (aget tgt j)]
          (if (and (not= v u) (not= (aget seen v) epoch))
            (do
              (aset seen v epoch)
              (let [dv (aget udeg v)]
                (if (or (< du dv) (and (= du dv) (< u v)))
                  (recur (inc j) (inc d))
                  (recur (inc j) d))))
            (recur (inc j) d)))
        d))))

(defnative fill-orient-dir! [off tgt udeg seen otgt u du epoch pos]
  (let [end (aget off (inc u))]
    (loop [j (aget off u) pos pos]
      (if (< j end)
        (let [v (aget tgt j)]
          (if (and (not= v u) (not= (aget seen v) epoch))
            (do
              (aset seen v epoch)
              (let [dv (aget udeg v)]
                (if (or (< du dv) (and (= du dv) (< u v)))
                  (do
                    (aset otgt pos v)
                    (recur (inc j) (inc pos)))
                  (recur (inc j) pos))))
            (recur (inc j) pos)))
        pos))))

(defnative lftj-intersect-count [otgt a-lo a-hi b-lo b-hi]
  (loop [pa a-lo pb b-lo acc 0]
    (if (and (< pa a-hi) (< pb b-hi))
      (let [va (aget otgt pa)
            vb (aget otgt pb)]
        (cond
          (= va vb) (recur (inc pa) (inc pb) (inc acc))
          (< va vb) (recur (inc pa) pb acc)
          :else (recur pa (inc pb) acc)))
      acc)))

(defnative lftj-intersect-emit! [otgt a-lo a-hi b-lo b-hi a b ta tb tc pos]
  (loop [pa a-lo pb b-lo pos pos]
    (if (and (< pa a-hi) (< pb b-hi))
      (let [va (aget otgt pa)
            vb (aget otgt pb)]
        (cond
          (= va vb)
          (let [;; Canonical ascending node order (x < y < z)
                x0 (if (< a b) a b)
                y0 (if (< a b) b a)
                x (if (< va x0) va x0)
                z (if (> va y0) va y0)
                y (if (< va x0) x0 (if (> va y0) y0 va))]
            (aset ta pos x)
            (aset tb pos y)
            (aset tc pos z)
            (recur (inc pa) (inc pb) (inc pos)))
          (< va vb) (recur (inc pa) pb pos)
          :else (recur pa (inc pb) pos)))
      pos)))

(defn- build-oriented-csr-native!
  "Build degree-oriented simple undirected CSR into `ooff` (nn+1) and `otgt`
   (sized >= ne), returning the oriented edge count. Each undirected edge is
   oriented from lower (deg, id) to higher (deg, id) and sorted ascending."
  [^long nn ^longs fo ^longs ft ^longs ro ^longs rt ^longs ooff ^longs otgt]
  (native [^long nn ^longs fo ^longs ft ^longs ro ^longs rt ^longs ooff ^longs otgt]
    (let [udeg (long-array nn)
          seen (long-array nn)]
      ;; Pass 1: exact simple undirected degree per vertex
      (loop [u 0 ep 0]
        (when (< u nn)
          (let [ep1 (inc ep)
                d1 (count-undir-deg-dir! fo ft seen u ep1 0)
                d2 (count-undir-deg-dir! ro rt seen u ep1 d1)]
            (aset udeg u d2)
            (recur (inc u) ep1))))
      ;; Pass 2: count oriented out-degree and prefix sum into ooff
      (let [ep2 (loop [u 0 ep nn cum 0]
                  (if (< u nn)
                    (let [ep1 (inc ep)
                          du (aget udeg u)
                          d1 (count-orient-dir! fo ft udeg seen u du ep1 0)
                          d2 (count-orient-dir! ro rt udeg seen u du ep1 d1)]
                      (aset ooff u cum)
                      (recur (inc u) ep1 (+ cum d2)))
                    (do
                      (aset ooff nn cum)
                      ep)))]
        ;; Pass 3: fill and sort each oriented adjacency list
        (loop [u 0 ep ep2]
          (when (< u nn)
            (let [ep1 (inc ep)
                  du (aget udeg u)
                  lo (aget ooff u)
                  p1 (fill-orient-dir! fo ft udeg seen otgt u du ep1 lo)
                  hi (fill-orient-dir! ro rt udeg seen otgt u du ep1 p1)]
              (sort-slice-long! otgt lo hi)
              (recur (inc u) ep1))))
        (aget ooff nn)))))

(defn- triangle-count-native
  [^long nn ^longs ooff ^longs otgt]
  (native [^long nn ^longs ooff ^longs otgt]
    (loop [a 0 total 0]
      (if (< a nn)
        (let [a-lo (aget ooff a)
              a-hi (aget ooff (inc a))
              t1 (loop [ia a-lo acc total]
                   (if (< ia a-hi)
                     (let [b (aget otgt ia)
                           b-lo (aget ooff b)
                           b-hi (aget ooff (inc b))]
                       (recur (inc ia) (+ acc (lftj-intersect-count otgt a-lo a-hi b-lo b-hi))))
                     acc))]
          (recur (inc a) t1))
        total))))

(defn- triangles-emit-native!
  [^long nn ^longs ooff ^longs otgt ^longs ta ^longs tb ^longs tc]
  (native [^long nn ^longs ooff ^longs otgt ^longs ta ^longs tb ^longs tc]
    (loop [a 0 pos 0]
      (if (< a nn)
        (let [a-lo (aget ooff a)
              a-hi (aget ooff (inc a))
              p1 (loop [ia a-lo pos pos]
                   (if (< ia a-hi)
                     (let [b (aget otgt ia)
                           b-lo (aget ooff b)
                           b-hi (aget ooff (inc b))]
                       (recur (inc ia) (lftj-intersect-emit! otgt a-lo a-hi b-lo b-hi a b ta tb tc pos)))
                     pos))]
          (recur (inc a) p1))
        pos))))

(defn triangle-count
  "Count distinct undirected triangles in the graph using worst-case optimal
   degree-oriented Leapfrog TrieJoin in O(E^{3/2})."
  [^Graph g]
  (let [nn (.n-nodes g)
        ne (.n-edges g)]
    (if (or (< nn 3) (< ne 3))
      0
      (let [[^longs ro ^longs rt] (rev-csr-pair g)
            ooff (long-array (unchecked-inc nn))
            otgt (long-array ne)]
        (build-oriented-csr-native! nn (.fwd-offsets g) (.fwd-targets g) ro rt ooff otgt)
        (triangle-count-native nn ooff otgt)))))

(defn triangles
  "Enumerate all distinct undirected triangles in the graph via degree-oriented
   Leapfrog TrieJoin in O(E^{3/2}). Returns rows of {:a n1 :b n2 :c n3} with
   decoded node values."
  [^Graph g]
  (let [nn (.n-nodes g)
        ne (.n-edges g)]
    (if (or (< nn 3) (< ne 3))
      []
      (let [[^longs ro ^longs rt] (rev-csr-pair g)
            ooff (long-array (unchecked-inc nn))
            otgt (long-array ne)
            _ (build-oriented-csr-native! nn (.fwd-offsets g) (.fwd-targets g) ro rt ooff otgt)
            cnt (triangle-count-native nn ooff otgt)]
        (if (zero? cnt)
          []
          (let [ta (long-array cnt)
                tb (long-array cnt)
                tc (long-array cnt)
                _ (triangles-emit-native! nn ooff otgt ta tb tc)
                ids (.ids g)]
            (loop [i 0 out (transient [])]
              (if (< i cnt)
                (let [a (aget ta i) b (aget tb i) c (aget tc i)]
                  (recur (unchecked-inc i)
                         (conj! out {:a (if ids (nth ids a) a)
                                     :b (if ids (nth ids b) b)
                                     :c (if ids (nth ids c) c)})))
                (persistent! out)))))))))

;; ── db integration ────────────────────────────────────────────────────
(defn graph-of
  "Build a graph from a relatum db. Takes a table name or a full query
   (e.g [[:from :Follows] [:where [> :ts 100]]]); rows must carry :src and
   :dst (and optionally :weight). opts remaps columns:
   {:src :from :dst :to :weight :w}. See `graph` for semantics."
  [db source & [opts]]
  (let [{:keys [src dst weight] :or {src :src dst :dst weight :weight}} opts
        rows (if (vector? source) (rel/q db source) (rel/q db [[:from source]]))
        edges (map (fn [r]
                     (let [e {:src (get r src) :dst (get r dst)}]
                       (if (some? weight)
                         (if-some [w (get r weight)] (assoc e :weight w) e)
                         e)))
                   rows)]
    (graph edges)))
