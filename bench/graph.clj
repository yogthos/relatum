;; Bench relatum.graph CSR build and traversal/analytics algorithms.
;; Run: jolt bench/graph.clj [V] [E]  (default V = 10000, E = 80000)

(require '[relatum.graph :as g])

(def V (if-let [a (first *command-line-args*)] (Long/parseLong a) 10000))
(def E (if-let [a (second *command-line-args*)] (Long/parseLong a) 80000))

;; Deterministic pseudo-random directed weighted graph (connected backbone + random edges)
(def edges
  (let [state (volatile! 123456789)
        next-r (fn [n]
                 (vswap! state #(mod (+ (* 1103515245 %) 12345) 2147483648))
                 (mod (quot @state 16) n))]
    (vec
      (concat
        ;; Ring backbone so graph is strongly connected
        (for [i (range V)]
          {:src i :dst (mod (inc i) V) :weight (+ 1.0 (double (mod i 10)))})
        (for [_ (range (- E V))]
          {:src (next-r V) :dst (next-r V) :weight (+ 0.5 (double (next-r 100)))})))))

(def unweighted-edges (mapv #(dissoc % :weight) edges))

(defn- now [] (System/nanoTime))

(defn- bench [label f]
  (dotimes [_ 2] (f))
  (let [t0 (now)
        _ (f)
        per (- (now) t0)
        iters (max 1 (min 200 (long (/ 2.0e8 (max 1 per)))))
        best (apply min
                    (repeatedly 3
                      #(let [s (now)]
                         (dotimes [_ iters] (f))
                         (- (now) s))))
        ms (/ best iters 1.0e6)]
    (println (format "%-34s %8.3f ms/op" label ms))
    ms))

(println "V =" V "nodes, E =" E "edges")
(println)

(def gr (g/graph unweighted-edges))
(def wgr (g/graph edges))

(bench "build graph (unweighted)" #(g/graph unweighted-edges))
(bench "build graph (weighted)" #(g/graph edges))
(bench "bfs (full)" #(doall (g/bfs gr 0)))
(bench "dfs (full)" #(doall (g/dfs gr 0)))
(bench "shortest-path (unweighted)" #(g/shortest-path gr 0 (quot V 2)))
(bench "dijkstra (full)" #(doall (g/dijkstra wgr 0)))
(bench "shortest-path (weighted)" #(g/shortest-path wgr 0 (quot V 2)))
(bench "pagerank (20 iters)" #(doall (g/pagerank gr :iters 20)))
(bench "connected-components" #(doall (g/connected-components gr)))
(bench "louvain" #(doall (g/louvain gr)))
(bench "clustering-coefficient" #(doall (g/clustering-coefficient gr)))
(bench "mst" #(doall (g/mst wgr)))
(bench "triangle-count (LFTJ)" #(g/triangle-count gr))
(bench "betweenness (sample 16)" #(doall (g/betweenness gr :sample 16)))
(bench "closeness (sample 16)" #(doall (g/closeness gr :sample 16)))
