(ns relatum.graph-test
  "Tests for the CSR graph specification."
  (:require [clojure.test :refer [deftest is testing]]
            [relatum.engine :as rel]
            [relatum.graph :as g]))

;; ── construction and accessors ─────────────────────────────────────────

(deftest build-simple-graph
  (let [edges [{:src 0 :dst 1}
               {:src 1 :dst 2}
               {:src 2 :dst 3}
               {:src 0 :dst 2}]
        graph (g/graph edges)]
    (is (= 4 (g/n-nodes graph)))
    (is (= 4 (g/n-edges graph)))
    (is (= 2 (g/degree graph 0)))
    (is (= 1 (g/degree graph 1)))
    (is (= 1 (g/degree graph 2)))
    (is (= 0 (g/degree graph 3)))
    (is (= 0 (g/in-degree graph 0)))
    (is (= 1 (g/in-degree graph 1)))
    (is (= 2 (g/in-degree graph 2)))
    (is (= 1 (g/in-degree graph 3)))))

(deftest build-graph-with-weights
  (let [graph (g/graph [{:src 0 :dst 1 :weight 2.5}
                        {:src 1 :dst 0 :weight 3.5}])
        nbrs (g/neighbors graph 0)]
    (is (= 2 (g/n-nodes graph)))
    (is (some? (.weights graph)))
    (is (= 1 (count nbrs)))
    (is (= [1 2.5] (first nbrs)))))

(deftest neighbors-no-weights
  (let [graph (g/graph [{:src 0 :dst 1} {:src 0 :dst 2}])
        nbrs (g/neighbors graph 0)]
    (is (= 2 (count nbrs)))
    (is (= [1 1.0] (first nbrs)))))

(deftest graph-weights-align-with-targets
  (let [gr (g/graph [{:src 0 :dst 2 :weight 20.0}
                     {:src 0 :dst 1 :weight 10.0}
                     {:src 0 :dst 3 :weight 30.0}])
        nbrs (into {} (g/neighbors gr 0))]
    (is (= 10.0 (nbrs 1)))
    (is (= 20.0 (nbrs 2)))
    (is (= 30.0 (nbrs 3)))))

;; ── dictionary encoding ────────────────────────────────────────────────

(deftest interning-assigns-dense-first-seen-ids
  (let [graph (g/graph [{:src :a :dst :b} {:src :b :dst :c}])]
    (is (= [:a :b :c] (g/nodes graph)))
    (is (= 1 (g/degree graph :a)))
    (is (= 1 (g/in-degree graph :c)))))

(deftest interning-is-first-seen-and-deterministic
  (let [edges (for [i (range 50)]
                {:src (keyword (str "n" i))
                 :dst (keyword (str "n" (rem (inc i) 50)))})
        expected (mapv #(keyword (str "n" %)) (range 50))]
    (is (= expected (vec (g/nodes (g/graph edges))))
        "ids follow first-seen order")
    (is (= expected (vec (g/nodes (g/graph edges))))
        "the same input interns the same way twice")
    (let [rev (vec (g/nodes (g/graph (reverse edges))))]
      (is (= 50 (count rev)))
      (is (= (set expected) (set rev))))))

(deftest integer-args-hit-value-first-then-id-on-interned-graphs
  (let [gr (g/graph [{:src 1 :dst :a} {:src :b :dst :a}])] ; ids: 1→0, :a→1, :b→2
    (is (= 0 (g/in-degree gr 1)) "the value 1 wins over internal id 1 (:a, whose in-degree is 2)")
    (is (= 0 (g/in-degree gr 2)) "2 is not a value, so it resolves to internal id 2 (:b)")
    (is (nil? (g/in-degree gr 9)) "9 is neither a value nor a valid id")))

(deftest integer-ids-resolve-in-degree-and-path-queries-on-interned-graphs
  (let [gr (g/graph [{:src :a :dst :b} {:src :b :dst :c}])] ; ids: :a→0, :b→1, :c→2
    (is (= 1 (g/degree gr 0)) "internal id 0 is :a")
    (is (= {:path [:a :b :c] :distance 2.0} (g/shortest-path gr 0 2))
        "path endpoints given as internal ids decode back to node values")))

(deftest interning-decodes-results
  (let [graph (g/graph [{:src :a :dst :b} {:src :b :dst :c}])
        d (into {} (map (juxt :node :distance)) (g/bfs graph :a))]
    (is (= 0 (d :a)))
    (is (= 1 (d :b)))
    (is (= 2 (d :c)))))

;; ── construction validation ────────────────────────────────────────────

(deftest rejects-edges-with-missing-endpoints
  (doseq [edges [[{}] [{:src 1}] [{:dst 1 :weight 2.0}] [{:src 1 :dst nil}]
                 [{:src :ok :dst 2} {}]]]
    (let [e (try (g/graph edges) nil (catch Throwable t t))]
      (is (= :missing-endpoint (:relatum/error (ex-data e)))
          (pr-str edges)))))

(deftest rejects-negative-integer-nodes
  (doseq [edges [[{:src -1 :dst 0}] [{:src 0 :dst -2}] [{:src -1 :dst :a}]]]
    (let [e (try (g/graph edges) nil (catch Throwable t t))]
      (is (= :negative-node (:relatum/error (ex-data e)))
          (pr-str edges)))))

(deftest rejects-negative-and-non-finite-weights
  (doseq [w [-1.0 ##Inf ##-Inf ##NaN]]
    (let [e (try (g/graph [{:src 0 :dst 1 :weight w}]) nil (catch Throwable t t))]
      (is (= :bad-weight (:relatum/error (ex-data e))) (pr-str w))))
  (is (= 2 (g/n-nodes (g/graph [{:src 0 :dst 1 :weight 0.0}])))
      "zero is a legal weight"))

;; ── db integration ─────────────────────────────────────────────────────

(deftest graph-of-builds-from-a-db-table
  (let [db (rel/transact {} [:insert :Follows {:src :alice :dst :bob}]
                         [:insert :Follows {:src :bob :dst :carol}])
        graph (g/graph-of db :Follows)]
    (is (= 3 (g/n-nodes graph)))
    (is (= #{[:bob 1.0]} (set (g/neighbors graph :alice))))))

(deftest graph-of-honors-column-options
  (let [db (rel/transact {} [:insert :Link {:from :a :to :b :w 7.0}])
        graph (g/graph-of db [[:from :Link]] {:src :from :dst :to :weight :w})]
    (is (= #{[:b 7.0]} (set (g/neighbors graph :a))))))

(deftest graph-of-rejects-rows-with-missing-endpoints
  (let [db (rel/transact {} [:insert :Link {:src :a}])
        e (try (g/graph-of db :Link) nil (catch Throwable t t))]
    (is (= :missing-endpoint (:relatum/error (ex-data e))))))

;; ── BFS / DFS ──────────────────────────────────────────────────────────

(deftest bfs-distances
  (let [gr (g/graph [{:src 0 :dst 1} {:src 1 :dst 2} {:src 2 :dst 3} {:src 0 :dst 2}])
        d (into {} (map (juxt :node :distance)) (g/bfs gr 0))]
    (is (= 4 (count d)))
    (is (= 0 (d 0)))
    (is (= 1 (d 1)))
    (is (= 1 (d 2)))
    (is (= 2 (d 3)))))

(deftest bfs-unreachable-is-nil
  (let [gr (g/graph [{:src :a :dst :b} {:src :c :dst :d}])
        d (into {} (map (juxt :node :distance)) (g/bfs gr :a))]
    (is (= 4 (count d)))
    (is (= 0 (d :a)))
    (is (= 1 (d :b)))
    (is (nil? (d :c)) "in the graph, just not reachable from :a")
    (is (nil? (d :d)))))

(deftest bfs-unknown-start-yields-all-nil
  (let [gr (g/graph [{:src 0 :dst 1}])]
    (is (every? #(nil? (:distance %)) (g/bfs gr :nope)))))

(deftest dfs-visits-all-reachable
  (let [gr (g/graph [{:src 0 :dst 1} {:src 1 :dst 2} {:src 2 :dst 3} {:src 0 :dst 2}])
        o (into {} (map (juxt :node :order)) (g/dfs gr 0))]
    (is (= 4 (count o)))
    (is (= #{0 1 2 3} (set (vals o))))
    (is (= 0 (o 0)))))

;; ── Dijkstra ───────────────────────────────────────────────────────────

(deftest dijkstra-shortest-paths
  (let [gr (g/graph [{:src 0 :dst 1 :weight 1.0}
                     {:src 1 :dst 2 :weight 1.0}
                     {:src 0 :dst 2 :weight 5.0}])
        d (into {} (map (juxt :node :distance)) (g/dijkstra gr 0))]
    (is (= 0.0 (d 0)))
    (is (= 1.0 (d 1)))
    (is (= 2.0 (d 2)))))

(deftest dijkstra-unreachable-is-nil
  (let [gr (g/graph [{:src :a :dst :b :weight 1.0} {:src :c :dst :d :weight 2.0}])
        d (into {} (map (juxt :node :distance)) (g/dijkstra gr :a))]
    (is (= 0.0 (d :a)))
    (is (= 1.0 (d :b)))
    (is (nil? (d :c)) "in the graph, just not reachable from :a")))

;; ── shortest-path ──────────────────────────────────────────────────────

(deftest shortest-path-unweighted-follows-bfs
  (let [gr (g/graph [{:src 0 :dst 1}
                     {:src 1 :dst 2}
                     {:src 0 :dst 2}])
        {:keys [path distance]} (g/shortest-path gr 0 2)]
    (is (= [0 2] path) "the direct edge is fewest hops")
    (is (= 1.0 distance))))

(deftest shortest-path-weighted-prefers-cheap-route
  (let [gr (g/graph [{:src 0 :dst 1 :weight 1.0}
                     {:src 1 :dst 2 :weight 1.0}
                     {:src 0 :dst 2 :weight 5.0}])
        {:keys [path distance]} (g/shortest-path gr 0 2)]
    (is (= [0 1 2] path))
    (is (= 2.0 distance))))

(deftest shortest-path-unreachable-is-nil
  (let [gr (g/graph [{:src 0 :dst 1} {:src 2 :dst 3}])]
    (is (nil? (g/shortest-path gr 0 3)))))

(deftest shortest-path-to-self
  (let [gr (g/graph [{:src 0 :dst 1}])]
    (is (= {:path [0] :distance 0.0} (g/shortest-path gr 0 0)))))

;; ── PageRank ───────────────────────────────────────────────────────────

(deftest pagerank-converges
  (let [gr (g/graph [{:src 0 :dst 1} {:src 1 :dst 2} {:src 2 :dst 0}
                     {:src 0 :dst 2} {:src 1 :dst 0}])
        r (g/pagerank gr :iters 30)
        total (transduce (map :rank) + 0.0 r)]
    (is (= 3 (count r)))
    (is (< 0.9 total 1.1) (str "Rank sum = " total))))

(deftest pagerank-single-node
  (let [gr (g/graph [{:src 0 :dst 0}])
        r (g/pagerank gr :iters 10)]
    (is (= 1 (count r)))
    (is (= 1.0 (:rank (first r))))))

(deftest page-rank-positional-matches-kwargs
  (let [gr (g/graph [{:src 0 :dst 1} {:src 1 :dst 2} {:src 2 :dst 0}
                     {:src 0 :dst 2} {:src 1 :dst 0}])
        r1 (g/page-rank gr 30 0.85)
        r2 (g/pagerank gr :iters 30 :damping 0.85)]
    (is (= (mapv :rank r1) (mapv :rank r2)))))

;; ── connected components ───────────────────────────────────────────────

(deftest connected-components-two-groups
  (let [gr (g/graph [{:src 0 :dst 1} {:src 1 :dst 2} {:src 3 :dst 4}])
        cc (into {} (map (juxt :node :component)) (g/connected-components gr))]
    (is (= 5 (count cc)))
    (is (= (cc 0) (cc 1) (cc 2)))
    (is (= (cc 3) (cc 4)))
    (is (not= (cc 0) (cc 3)))))

(deftest connected-components-single-edge
  (let [gr (g/graph [{:src 0 :dst 1}])
        cc (into {} (map (juxt :node :component)) (g/connected-components gr))]
    (is (= (cc 0) (cc 1)))))

(deftest connected-components-fully-connected
  (let [gr (g/graph [{:src 0 :dst 1} {:src 0 :dst 2} {:src 1 :dst 0}
                     {:src 1 :dst 2} {:src 2 :dst 0} {:src 2 :dst 1}])
        cc (into {} (map (juxt :node :component)) (g/connected-components gr))
        comp (cc 0)]
    (is (every? #(= comp %) (vals cc)))))

(deftest component-representative-is-a-decoded-node
  (let [gr (g/graph [{:src :x :dst :y} {:src :y :dst :z} {:src :p :dst :q}])
        cc (into {} (map (juxt :node :component)) (g/connected-components gr))]
    (is (contains? #{:x :y :z} (cc :x)))
    (is (contains? #{:p :q} (cc :p)))))

(deftest connected-components-stays-linear-on-a-zigzag-path
  ;; The path visits ids 0, n-1, 1, n-2, ... so every other hop descends in
  ;; id order: the worst case for sweep-based label propagation, which needs
  ;; one full pass per descent. A flood fill must stay O(V+E) regardless.
  (let [n 8000
        path (interleave (range (quot n 2)) (range (dec n) (dec (quot n 2)) -1))
        edges (map (fn [[a b]] {:src a :dst b}) (partition 2 1 path))
        gr (g/graph edges)
        t0 (System/nanoTime)
        r (doall (g/connected-components gr))
        ms (/ (- (System/nanoTime) t0) 1.0e6)]
    (is (= n (count r)))
    (is (every? #(= 0 %) (map :component r))
        "the path is a single component and its smallest id is 0")
    (is (< ms 1000) (str "took " ms " ms; must not degrade with diameter"))))

;; ── larger graph / degenerate cases ────────────────────────────────────

(deftest build-large-graph
  (let [n 10000
        edges (map (fn [i] {:src (rem i 100) :dst (rem (inc i) 100)}) (range n))
        graph (g/graph edges)]
    (is (= 100 (g/n-nodes graph)))
    (is (= n (g/n-edges graph)))))

(deftest empty-graph
  (let [gr (g/graph [])]
    (is (= 0 (g/n-nodes gr)))
    (is (= 0 (g/n-edges gr)))
    (is (= [] (g/nodes gr)))
    (is (empty? (g/bfs gr 0)))
    (is (empty? (g/connected-components gr)))
    (is (empty? (g/pagerank gr)))))

(deftest self-loops-and-parallel-edges
  (let [gr (g/graph [{:src 0 :dst 0} {:src 0 :dst 1} {:src 0 :dst 1}])]
    (is (= 2 (g/n-nodes gr)))
    (is (= 3 (g/n-edges gr)))
    (is (= 3 (g/degree gr 0)))
    (is (= 2 (g/in-degree gr 1)))))

;; ── sorted CSR, has-edge?, PageRank tol, zero-weight Dijkstra ──────────

(deftest has-edge-and-high-degree-hub-sorting
  ;; Degree > 32 triggers the in-place heapsort branch in sort-slice-long!
  (let [edges (for [i (range 60 0 -1)] {:src 0 :dst i :weight (double i)})
        gr (g/graph edges)]
    (is (g/has-edge? gr 0 1))
    (is (g/has-edge? gr 0 30))
    (is (g/has-edge? gr 0 60))
    (is (not (g/has-edge? gr 1 0)))
    (is (not (g/has-edge? gr 0 99)))
    (is (not (g/has-edge? gr :nope 0)))
    (is (= (range 1 61) (map first (g/neighbors gr 0)))
        "adjacency list sorted ascending with weights aligned")
    (is (= (map double (range 1 61)) (map second (g/neighbors gr 0))))))

(deftest pagerank-odd-iters-and-tolerance
  (let [gr (g/graph [{:src 0 :dst 1} {:src 1 :dst 2} {:src 2 :dst 0}
                     {:src 0 :dst 2} {:src 1 :dst 0}])
        r-odd (g/pagerank gr :iters 21)
        r-tol (g/pagerank gr :iters 200 :tol 1e-9)]
    (is (< 0.99 (transduce (map :rank) + 0.0 r-odd) 1.01))
    (is (< 0.99 (transduce (map :rank) + 0.0 r-tol) 1.01))
    (doseq [[a b] (map vector r-odd r-tol)]
      (is (< (Math/abs (- (:rank a) (:rank b))) 1e-4)))))

(deftest dijkstra-zero-weight-cycle-and-parallel-edges
  (let [gr (g/graph [{:src 0 :dst 1 :weight 0.0}
                     {:src 1 :dst 0 :weight 0.0}
                     {:src 0 :dst 2 :weight 10.0}
                     {:src 0 :dst 2 :weight 2.5}
                     {:src 1 :dst 2 :weight 1.5}])
        d (into {} (map (juxt :node :distance)) (g/dijkstra gr 0))]
    (is (= 0.0 (d 0)))
    (is (= 0.0 (d 1)))
    (is (= 1.5 (d 2)))
    (is (= {:path [0 1 2] :distance 1.5} (g/shortest-path gr 0 2)))))

;; ── topsort ────────────────────────────────────────────────────────────

(deftest topsort-orders-dag-and-rejects-cycles
  (let [dag (g/graph [{:src :a :dst :b} {:src :a :dst :c}
                      {:src :b :dst :d} {:src :c :dst :d}])
        res (g/topsort dag)
        pos (into {} (map (juxt :node :order)) res)]
    (is (= 4 (count res)))
    (is (< (pos :a) (pos :b)))
    (is (< (pos :a) (pos :c)))
    (is (< (pos :b) (pos :d)))
    (is (< (pos :c) (pos :d))))
  (is (= [] (g/topsort (g/graph []))))
  (let [cyc (g/graph [{:src 0 :dst 1} {:src 1 :dst 2} {:src 2 :dst 0}])
        err (try (g/topsort cyc) nil (catch Throwable t (ex-data t)))]
    (is (= :graph-cycle (:relatum/error err)))
    (is (= 3 (:remaining err)))))

;; ── louvain ────────────────────────────────────────────────────────────

(deftest louvain-separates-two-cliques
  (let [c1 (for [i (range 4) j (range (inc i) 4)] {:src i :dst j})
        c2 (for [i (range 4 8) j (range (inc i) 8)] {:src i :dst j})
        gr (g/graph (concat c1 c2 [{:src 3 :dst 4}]))
        comms (into {} (map (juxt :node :community)) (g/louvain gr))]
    (is (= 8 (count comms)))
    (is (= (comms 0) (comms 1) (comms 2) (comms 3)))
    (is (= (comms 4) (comms 5) (comms 6) (comms 7)))
    (is (not= (comms 0) (comms 4)))))

;; ── clustering coefficient ─────────────────────────────────────────────

(deftest clustering-coefficient-exact
  (testing "triangle has coefficient 1.0 whether edges are one-way or two-way"
    (let [one-way (g/graph [{:src 0 :dst 1} {:src 1 :dst 2} {:src 0 :dst 2}])
          two-way (g/graph [{:src 0 :dst 1} {:src 1 :dst 0}
                            {:src 1 :dst 2} {:src 2 :dst 1}
                            {:src 0 :dst 2} {:src 2 :dst 0}
                            {:src 0 :dst 0}])]
      (is (every? #(= 1.0 (:coefficient %)) (g/clustering-coefficient one-way)))
      (is (every? #(= 1.0 (:coefficient %)) (g/clustering-coefficient two-way)))))
  (testing "star center has 0.0"
    (let [star (g/graph [{:src :hub :dst :a} {:src :hub :dst :b} {:src :hub :dst :c}])
          m (into {} (map (juxt :node :coefficient)) (g/clustering-coefficient star))]
      (is (= 0.0 (m :hub)))
      (is (= 0.0 (m :a))))))

;; ── betweenness & closeness ────────────────────────────────────────────

(deftest betweenness-path-graph-exact
  ;; 0 - 1 - 2 - 3 - 4: exact undirected betweenness = [0, 3, 4, 3, 0]
  (let [gr (g/graph [{:src 0 :dst 1} {:src 1 :dst 2} {:src 2 :dst 3} {:src 3 :dst 4}])
        m (into {} (map (juxt :node :centrality)) (g/betweenness gr))]
    (is (= 0.0 (m 0)))
    (is (= 3.0 (m 1)))
    (is (= 4.0 (m 2)))
    (is (= 3.0 (m 3)))
    (is (= 0.0 (m 4))))
  (let [gr (g/graph [{:src 0 :dst 1} {:src 1 :dst 2} {:src 2 :dst 3} {:src 3 :dst 4}])
        s (g/betweenness gr :sample 2)]
    (is (= 5 (count s)))
    (is (every? #(>= (:centrality %) 0.0) s))))

(deftest closeness-star-graph-exact
  ;; Star with center 0 and 4 leaves: center dist sum = 4 (4/4 = 1.0);
  ;; each leaf has dist 1 to center + 2 to 3 other leaves = 7 (4/7).
  (let [gr (g/graph [{:src 0 :dst 1} {:src 0 :dst 2} {:src 0 :dst 3} {:src 0 :dst 4}])
        m (into {} (map (juxt :node :centrality)) (g/closeness gr))]
    (is (= 1.0 (m 0)))
    (is (< (Math/abs (- (/ 4.0 7.0) (m 1))) 1e-12))))

;; ── MST (Kruskal) ──────────────────────────────────────────────────────

(deftest mst-finds-minimum-spanning-tree-and-forest
  (let [gr (g/graph [{:src :a :dst :b :weight 1.0}
                     {:src :b :dst :c :weight 2.0}
                     {:src :a :dst :c :weight 5.0}
                     {:src :c :dst :d :weight 1.5}
                     {:src :b :dst :d :weight 4.0}
                     {:src :a :dst :a :weight 0.1}])
        tree (g/mst gr)]
    (is (= 3 (count tree)))
    (is (= 4.5 (reduce + 0.0 (map :weight tree))))
    (is (= [1.0 1.5 2.0] (mapv :weight tree))))
  (testing "disconnected graph returns spanning forest"
    (let [gr (g/graph [{:src 0 :dst 1 :weight 2.0}
                       {:src 2 :dst 3 :weight 3.0}])
          forest (g/mst gr)]
      (is (= 2 (count forest)))
      (is (= 5.0 (reduce + 0.0 (map :weight forest)))))))

;; ── Triangles (LFTJ) ───────────────────────────────────────────────────

(deftest triangles-lftj-cliques-bipartite-and-dedup
  (testing "K4 has 4 triangles; K5 has 10"
    (let [k4 (g/graph (for [i (range 4) j (range (inc i) 4)] {:src i :dst j}))
          k5 (g/graph (for [i (range 5) j (range (inc i) 5)] {:src i :dst j}))]
      (is (= 4 (g/triangle-count k4)))
      (is (= #{{:a 0 :b 1 :c 2} {:a 0 :b 1 :c 3} {:a 0 :b 2 :c 3} {:a 1 :b 2 :c 3}}
             (set (g/triangles k4))))
      (is (= 10 (g/triangle-count k5)))
      (is (= 10 (count (g/triangles k5))))))
  (testing "parallel, bidirectional, and self-loop edges do not double count"
    (let [gr (g/graph [{:src :x :dst :y} {:src :y :dst :x} {:src :x :dst :y}
                       {:src :y :dst :z} {:src :z :dst :x} {:src :x :dst :x}])]
      (is (= 1 (g/triangle-count gr)))
      (is (= [{:a :x :b :y :c :z}] (g/triangles gr)))))
  (testing "bipartite graph has 0 triangles"
    (let [bip (g/graph (for [i (range 5) j (range 5 10)] {:src i :dst j}))]
      (is (= 0 (g/triangle-count bip)))
      (is (= [] (g/triangles bip))))))

;; ── PR #8 / PR #9 regression tests ─────────────────────────────────────

(deftest rejects-out-of-range-integer-node-ids-and-interns-mixed-graphs
  (testing "dense integer graphs reject huge and BigInt node IDs with :node-out-of-range"
    (doseq [v [Long/MAX_VALUE
               (bit-shift-left 1 60)
               (dec (bit-shift-left 1 32))
               2147483646
               100000000000000000000N]]
      (let [err (try (g/graph [{:src 0 :dst v}]) nil (catch Throwable t (ex-data t)))]
        (is (= :node-out-of-range (:relatum/error err)) (pr-str v))
        (is (= :dst (:which err)) (pr-str v))
        (is (= v (:node err)) (pr-str v))))
    (let [err (try (g/graph [{:src 2147483646 :dst 0}]) nil (catch Throwable t (ex-data t)))]
      (is (= :node-out-of-range (:relatum/error err)))
      (is (= :src (:which err)))
      (is (= 2147483646 (:node err)))))
  (testing "mixed-type graphs with large positive integers intern cleanly"
    (let [gr (g/graph [{:src 9000000000000000000 :dst :a}])]
      (is (= 2 (g/n-nodes gr)))
      (is (g/has-edge? gr 9000000000000000000 :a)))))

(deftest closeness-sampled-approximates-unsampled-nodes
  ;; On K10 with :sample 3, every node (sampled and unsampled) should get 1.0
  (let [k10 (g/graph (for [i (range 10) j (range (inc i) 10)] {:src i :dst j}))
        res (g/closeness k10 :sample 3)]
    (is (= 10 (count res)))
    (is (every? #(< (Math/abs (- 1.0 (:centrality %))) 1e-12) res))))

(deftest strided-sampling-covers-full-node-range
  (testing "closeness with sample > nn/2 covers trailing components"
    ;; 5 disjoint edges (0-1) (2-3) (4-5) (6-7) (8-9)
    (let [gr (g/graph [{:src 0 :dst 1} {:src 2 :dst 3} {:src 4 :dst 5}
                       {:src 6 :dst 7} {:src 8 :dst 9}])
          res (g/closeness gr :sample 6)]
      (is (every? #(pos? (:centrality %)) res))))
  (testing "betweenness with sample > nn/2 covers trailing component"
    ;; Two disjoint paths: 0-1-2-3-4-5-6 and 7-8-9
    (let [gr (g/graph [{:src 0 :dst 1} {:src 1 :dst 2} {:src 2 :dst 3}
                       {:src 3 :dst 4} {:src 4 :dst 5} {:src 5 :dst 6}
                       {:src 7 :dst 8} {:src 8 :dst 9}])
          m (into {} (map (juxt :node :centrality)) (g/betweenness gr :sample 7))]
      (is (pos? (m 8))))))

(deftest pagerank-negative-odd-iters-returns-uniform
  (let [gr (g/graph [{:src 0 :dst 1} {:src 1 :dst 2} {:src 2 :dst 0}])]
    (doseq [it [-1 -3]]
      (let [res (g/pagerank gr :iters it)]
        (is (= 3 (count res)))
        (is (every? #(< (Math/abs (- (/ 1.0 3.0) (:rank %))) 1e-12) res)
            (str "iters=" it))))))

(deftest betweenness-deep-ladder-no-overflow-and-exact-brandes
  (testing "exact Brandes on diamond (undirected 4-cycle)"
    (let [gr (g/graph [{:src 0 :dst 1} {:src 0 :dst 2} {:src 1 :dst 3} {:src 2 :dst 3}])
          m (into {} (map (juxt :node :centrality)) (g/betweenness gr))]
      (doseq [n [0 1 2 3]]
        (is (< (Math/abs (- 0.5 (m n))) 1e-12)))))
  (testing "1030-layer 2-wide ladder has finite non-NaN betweenness"
    (let [edges (for [k (range 1029)
                      [u v] [[(* 2 k) (* 2 (inc k))]
                             [(* 2 k) (inc (* 2 (inc k)))]
                             [(inc (* 2 k)) (* 2 (inc k))]
                             [(inc (* 2 k)) (inc (* 2 (inc k)))]]]
                  {:src u :dst v})
          ladder (g/graph edges)
          res (g/betweenness ladder :sample 4)]
      (is (= 2060 (count res)))
      (is (every? (fn [{:keys [centrality]}]
                    (and (not (Double/isNaN centrality))
                         (not (Double/isInfinite centrality))
                         (>= centrality 0.0)))
                  res))
      (is (some #(pos? (:centrality %)) res)))))

(deftest louvain-self-loop-empty-community-move
  ;; 4-edge graph where node 1 has a self-loop and must leave {1,7,8} into its own singleton
  (let [gr (g/graph [{:src 8 :dst 7} {:src 1 :dst 8} {:src 1 :dst 1} {:src 2 :dst 0}])
        comms (into {} (map (juxt :node :community)) (g/louvain gr))]
    (is (= (comms 0) (comms 2)))
    (is (= (comms 7) (comms 8)))
    (is (not= (comms 1) (comms 7)))
    (is (not= (comms 1) (comms 0)))))

(deftest dijkstra-and-shortest-path-overflow-to-inf
  (let [gr (g/graph [{:src 0 :dst 1 :weight 1e308}
                     {:src 1 :dst 2 :weight 1e308}
                     {:src 3 :dst 4 :weight 1.0}])
        d (into {} (map (juxt :node :distance)) (g/dijkstra gr 0))
        sp (g/shortest-path gr 0 2)]
    (is (= 0.0 (d 0)))
    (is (= 1e308 (d 1)))
    (is (and (some? (d 2)) (Double/isInfinite (d 2))))
    (is (nil? (d 3)))
    (is (nil? (d 4)))
    (is (= [0 1 2] (:path sp)))
    (is (and (some? (:distance sp)) (Double/isInfinite (:distance sp))))
    (is (nil? (g/shortest-path gr 0 3)))))

(deftest closeness-wasserman-faust-disconnected
  ;; Isolated pair (0-1) + 5-node star (2 connected to 3,4,5,6); nn = 7
  ;; WF(0) = (1/6) * (1/1) = 1/6; WF(2) = (4/6) * (4/4) = 4/6
  (let [gr (g/graph [{:src 0 :dst 1}
                     {:src 2 :dst 3} {:src 2 :dst 4} {:src 2 :dst 5} {:src 2 :dst 6}])
        m (into {} (map (juxt :node :centrality)) (g/closeness gr))]
    (is (< (Math/abs (- (/ 1.0 6.0) (m 0))) 1e-12))
    (is (< (Math/abs (- (/ 4.0 6.0) (m 2))) 1e-12))
    (is (< (m 0) (m 2)))))

(deftest graph-of-nil-weight-and-string-keys
  (testing "{:weight nil} builds an unweighted graph"
    (let [db (rel/transact {} [:insert :Follows {:src :a :dst :b :weight 5.0}])
          gr (g/graph-of db :Follows {:weight nil})]
      (is (nil? (.weights gr)))
      (is (= #{[:b 1.0]} (set (g/neighbors gr :a))))))
  (testing "string column keys work without ClassCastException"
    (let [db (rel/transact {} [:insert :StrEdges {"src" :a "dst" :b "w" 3.5}])
          gr (g/graph-of db :StrEdges {:src "src" :dst "dst" :weight "w"})]
      (is (= #{[:b 3.5]} (set (g/neighbors gr :a)))))))
