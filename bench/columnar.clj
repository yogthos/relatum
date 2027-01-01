;; Benchmark relatum.columnar native analytical kernels against plain Clojure
;; and cold relatum.engine/q at N = 100,000 rows.
;; Run: jolt bench/columnar.clj

(require '[relatum.columnar :as col]
         '[relatum.engine :as rel]
         '[jolt.native :as jn])

(def N 100000)
(def M 10000)

(def depts ["eng" "sales" "ops" "hr" "finance" "legal" "support" "it" "research" "marketing"])
(def statuses [:open :pending :closed :cancelled])

(def rows
  (vec (map (fn [i]
              {:id i
               :cust-id (mod (* i 37) M)
               :dept (nth depts (mod i 10))
               :status (nth statuses (mod (* i 3) 4))
               :qty (inc (mod (* i 13) 40))
               :price (+ 1.5 (* 0.25 (double (mod (* i 17) 200))))
               :bucket (quot i 1024)})
            (range N))))

(def custs
  (vec (map (fn [i] {:cid i :region (nth ["na" "eu" "apac" "latam"] (mod i 4))})
            (range M))))

(def db (rel/transact {} {:orders rows :custs custs}))

(defn- now [] (System/nanoTime))
(defn- round2 [x] (/ (long (+ 0.5 (* 100.0 x))) 100.0))

(defn- bench [label f]
  (dotimes [_ 2] (f))
  (let [t0 (now) _ (f) per (- (now) t0)
        iters (max 1 (min 5000 (long (/ 2.5e8 (max 1 per)))))
        best (apply min (repeatedly 3 (fn []
                                        (let [s (now)]
                                          (dotimes [_ iters] (f))
                                          (- (now) s)))))
        ms (round2 (/ best iters 1.0e6))]
    (println (format "%-44s %8.2f ms/op  (iters=%d)" label ms iters))
    ms))

(println "N =" N "orders, M =" M "custs | JIT =" (jn/jit?) "| native regions =" (count (jn/linked-regions)))
(println)

(println "---- build & cache ----")
(bench "columnize build (100k rows, 7 cols)" #(do (col/clear-cache!) (col/columnize db :orders)))
(def ct-orders (col/columnize db :orders))
(def ct-orders-sorted (col/columnize db :orders {:sort-by :id}))
(def ct-custs (col/columnize db :custs))
(bench "columnize cached hit" #(col/columnize db :orders))

(println)
(println "---- whole-table aggregates (zone maps O(N/1024)) ----")
(def t-plain-sum (bench "plain reduce + qty" #(reduce (fn [^long s r] (+ s (long (:qty r)))) 0 rows)))
(def t-rel-sum   (bench "rel/q cold agg sum+min+max" #(rel/q db [[:from :orders] [:agg [] [:s [rel/sum :qty]] [:mn [min :qty]] [:mx [max :qty]]]])))
(def t-col-sum   (bench "columnar aggregate sum+min+max" #(col/aggregate ct-orders {:s [:sum :qty] :mn [:min :qty] :mx [:max :qty]})))
(println (format "  => columnar vs rel/q: %.1fx | vs plain reduce: %.1fx" (/ t-rel-sum (max 0.001 t-col-sum)) (/ t-plain-sum (max 0.001 t-col-sum))))

(println)
(println "---- morsel filters (count matching) ----")
(def t-rel-flt (bench "rel/q cold filter (= :dept \"eng\")" #(count (rel/q db [[:from :orders] [:where [= :dept "eng"]]]))))
(def t-col-flt (bench "columnar select-rows (= :dept \"eng\")" #(:count (col/select-rows ct-orders [= :dept "eng"]))))
(println (format "  => columnar select-rows vs rel/q: %.1fx" (/ t-rel-flt (max 0.001 t-col-flt))))

(def t-rel-zm  (bench "rel/q cold range (>= :bucket 80)" #(count (rel/q db [[:from :orders] [:where [>= :bucket 80]]]))))
(def t-col-zm  (bench "columnar zonemap range (>= :bucket 80)" #(:count (col/select-rows ct-orders-sorted [>= :bucket 80]))))
(println (format "  => columnar zonemap range vs rel/q: %.1fx" (/ t-rel-zm (max 0.001 t-col-zm))))

(def t-rel-jit (bench "rel/q compound (> (* :price :qty) 250)" #(count (rel/q db [[:from :orders] [:where [:and [> [* :price :qty] 250.0] [< :qty 20]]]]))))
(def t-col-jit (bench "columnar native-fn fused compound" #(:count (col/select-rows ct-orders [:and [> [* :price :qty] 250.0] [< :qty 20]]))))
(println (format "  => columnar native-fn fused vs rel/q: %.1fx" (/ t-rel-jit (max 0.001 t-col-jit))))

(println)
(println "---- dense direct-index & composite group-by ----")
(def t-rel-g1 (bench "rel/q group-by [:dept] sum+count" #(rel/q db [[:from :orders] [:agg [:dept] [:n count] [:s [rel/sum :qty]]]])))
(def t-col-g1 (bench "columnar dense group-by [:dept]" #(col/group-by ct-orders [:dept] {:n [:count] :s [:sum :qty]})))
(println (format "  => columnar dense 1-key vs rel/q: %.1fx" (/ t-rel-g1 (max 0.001 t-col-g1))))

(def t-rel-g2 (bench "rel/q group-by [:dept :status] sum+count" #(rel/q db [[:from :orders] [:agg [:dept :status] [:n count] [:s [rel/sum :qty]]]])))
(def t-col-g2 (bench "columnar composite [:dept :status]" #(col/group-by ct-orders [:dept :status] {:n [:count] :s [:sum :qty]})))
(println (format "  => columnar composite 2-key vs rel/q: %.1fx" (/ t-rel-g2 (max 0.001 t-col-g2))))

(println)
(println "---- chunk-pruned bounded-heap Top-K ----")
(def t-rel-tk (bench "rel/q cold :sort-limit 10 [:price :desc]" #(rel/q db [[:from :orders] [:sort-limit 10 [:price :desc]]])))
(def t-col-tk (bench "columnar top-k 10 :price :desc" #(col/top-k ct-orders 10 :price :desc)))
(println (format "  => columnar top-k vs rel/q: %.1fx" (/ t-rel-tk (max 0.001 t-col-tk))))

(println)
(println "---- native open-addressing int hash join (100k x 10k) ----")
(def t-rel-jn (bench "rel/q cold join orders x custs" #(count (rel/q db [[:from :orders] [:join [[:from :custs]] {:cust-id :cid}]]))))
(def t-col-jn (bench "columnar native hash-join (idx pairs)" #(:count (col/hash-join ct-orders ct-custs :cust-id :cid))))
(println (format "  => columnar hash-join vs rel/q: %.1fx" (/ t-rel-jn (max 0.001 t-col-jn))))

(println)
(println "---- count-distinct (exact vs HyperLogLog) ----")
(def t-plain-cd (bench "plain (count (into #{} (map :cust-id)))" #(count (into #{} (map :cust-id) rows))))
(def t-col-cd   (bench "columnar exact count-distinct :cust-id" #(col/count-distinct ct-orders :cust-id)))
(def t-col-hll  (bench "columnar HLL count-distinct-approx" #(col/count-distinct-approx ct-orders :cust-id)))
(println (format "  => exact cd=%d, HLL=%d | exact vs plain: %.1fx | HLL vs plain: %.1fx"
                 (col/count-distinct ct-orders :cust-id)
                 (col/count-distinct-approx ct-orders :cust-id)
                 (/ t-plain-cd (max 0.001 t-col-cd))
                 (/ t-plain-cd (max 0.001 t-col-hll))))
