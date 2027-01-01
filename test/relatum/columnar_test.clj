(ns relatum.columnar-test
  "Differential & edge-case tests for relatum.columnar against relatum.engine/q."
  (:require [clojure.test :refer [deftest is testing]]
            [jolt.native :as jn]
            [relatum.columnar :as col]
            [relatum.core :as rc]
            [relatum.engine :as rel]
            [relatum.schema :as s]))

(defn- make-dataset [n]
  (let [depts ["eng" "sales" "ops" "hr" "finance" "legal" "it" "support"]
        statuses [:open :pending :closed :cancelled]]
    (mapv (fn [i]
            {:id i
             :dept (nth depts (mod (* i 7) (count depts)))
             :status (nth statuses (mod (* i 3) (count statuses)))
             :tier (- (mod i 11) 5) ;; negative + positive bounded int (-5..5)
             :qty (inc (mod (* i 13) 40))
             :price (+ 1.5 (* 0.25 (double (mod (* i 17) 200))))
             :active (zero? (mod i 3))
             :bucket (quot i 1024)})
          (range n))))

(deftest columnize-caching-and-schema-integration
  (col/clear-cache!)
  (s/create-table* :col-test-emp
                   [[:id :int :primary :key]
                    [:dept :text]
                    [:salary :int]
                    [:score :real]
                    [:active :bool]])
  (let [db0 (rc/create-db)
        db1 (rc/insert-many db0 :col-test-emp
                            [{:id 1 :dept "eng" :salary 100 :score 1.5 :active true}
                             {:id 2 :dept "ops" :salary 200 :score 2.5 :active false}])
        ct1a (col/columnize db1 :col-test-emp)
        ct1b (col/columnize db1 :col-test-emp)
        db2 (rc/insert db1 :col-test-emp {:id 3 :dept "hr" :salary 150 :score 3.0 :active true})
        ct2 (col/columnize db2 :col-test-emp)]
    (is (identical? ct1a ct1b) "repeated columnize on unchanged db snapshot hits cache")
    (is (not (identical? ct1a ct2)) "transaction invalidates columnar cache")
    (is (= 2 (:n ct1a)))
    (is (= 3 (:n ct2)))
    (is (= :int (get-in ct2 [:columns :salary :kind])))
    (is (= :real (get-in ct2 [:columns :score :kind])))
    (is (= :bool (get-in ct2 [:columns :active :kind])))
    (is (= :dict (get-in ct2 [:columns :dept :kind]))))
  (testing "empty and chunk-boundary table sizes"
    (doseq [n [0 1 1024 1025 2048]]
      (let [ct (col/columnize-rows (make-dataset n))]
        (is (= n (:n ct)))
        (is (= n (:count (col/aggregate ct {:count [:count]}))))))))

(deftest morsel-filters-and-zonemap-skipping-match-relatum
  (let [rows (make-dataset 3500) ;; 4 chunks: 1024, 1024, 1024, 428
        db (rel/transact {} {:t rows})
        ct (col/columnize db :t)]
    (testing "zone maps actually produce SEG-NONE (0) and SEG-ALL (1) on clustered/sorted columns"
      (let [ct-sorted (col/columnize db :t {:sort-by :id})
            sel (col/select-rows ct-sorted [>= :bucket 2])
            flags (vec (for [c (range (:n-chunks sel))] (aget ^longs (:seg-flags sel) c)))]
        (is (= [col/SEG-NONE col/SEG-NONE col/SEG-ALL col/SEG-ALL] flags))
        (is (= (- 3500 2048) (:count sel)))))

    (testing "all 6 comparison ops on :int, :real, :dict, :bool match rel/q"
      (doseq [pred [[= :id 1500]
                    [not= :id 1500]
                    [< :qty 10]
                    [<= :qty 10]
                    [> :qty 30]
                    [>= :qty 30]
                    [> 15 :qty]
                    [= :price 10.5]
                    [< :price 12.0]
                    [>= :price 40.0]
                    [= :dept "eng"]
                    [not= :dept "eng"]
                    [= :dept "nonexistent"]
                    [not= :dept "nonexistent"]
                    [= :status :open]
                    [= :active true]
                    [= :active false]
                    [< :dept "legal"]
                    [contains? #{"eng" "ops" "hr"} :dept]
                    [contains? #{:open :closed} :status]
                    [:and [= :dept "eng"] [>= :qty 20] [< :price 30.0]]
                    [:or [= :dept "eng"] [= :status :cancelled]]
                    [:or [< :id 50] [>= :id 3450]]
                    [:not [= :dept "eng"]]
                    [:and [:or [= :dept "eng"] [= :dept "ops"]] [:not [= :active false]]]]]
        (let [expected (set (rel/q db [[:from :t] [:where pred]]))
              actual (set (col/filter ct pred))]
          (is (= expected actual) (str "filter mismatch for " pred)))))))

(deftest nullable-columns-filters-and-aggregates
  (let [rows (mapv (fn [i]
                     {:id i
                      :x (when (not (zero? (mod i 5))) (- i 50))
                      :r (when (not (zero? (mod i 7))) (* 1.5 (double i)))
                      :d (when (not (zero? (mod i 4))) (nth ["a" "b" "c"] (mod i 3)))})
                   (range 1200))
        db (rel/transact {} {:t rows})
        ct (col/columnize db :t)]
    (is (true? (get-in ct [:columns :x :has-nulls?])))
    (is (= (set (filter #(nil? (:x %)) rows)) (set (col/filter ct [nil? :x]))))
    (is (= (set (filter #(some? (:x %)) rows)) (set (col/filter ct [some? :x]))))
    (is (= (set (filter #(and (some? (:x %)) (> (:x %) 100)) rows))
           (set (col/filter ct [> :x 100]))))
    (is (= (set (filter #(and (some? (:r %)) (<= (:r %) 300.0)) rows))
           (set (col/filter ct [<= :r 300.0]))))
    (is (= (set (filter #(= "a" (:d %)) rows))
           (set (col/filter ct [= :d "a"]))))
    (is (= (set (filter #(not= "a" (:d %)) rows))
           (set (col/filter ct [not= :d "a"]))))

    (testing "aggregates skip nulls accurately"
      (let [non-nil-x (keep :x rows)
            non-nil-r (keep :r rows)
            res (col/aggregate ct {:cnt [:count]
                                   :xcnt [:count :x]
                                   :xsum [:sum :x]
                                   :xmin [:min :x]
                                   :xmax [:max :x]
                                   :rcnt [:count :r]
                                   :rsum [:sum :r]
                                   :rmin [:min :r]
                                   :rmax [:max :r]})]
        (is (= 1200 (:cnt res)))
        (is (= (count non-nil-x) (:xcnt res)))
        (is (= (reduce + non-nil-x) (:xsum res)))
        (is (= (apply min non-nil-x) (:xmin res)))
        (is (= (apply max non-nil-x) (:xmax res)))
        (is (= (count non-nil-r) (:rcnt res)))
        (is (< (Math/abs (- (reduce + non-nil-r) (:rsum res))) 1e-6))
        (is (= (apply min non-nil-r) (:rmin res)))
        (is (= (apply max non-nil-r) (:rmax res)))))))

(deftest jit-fused-native-fn-expression-compiler
  (let [rows (make-dataset 2500)
        db (rel/transact {} {:t rows})
        ct (col/columnize db :t)]
    (testing "compound arithmetic numeric predicates match rel/q"
      (doseq [pred [[> [* :price :qty] 250.0]
                    [:and [> [* :price :qty] 200.0] [< :qty 20]]
                    [:or [< [+ :id :qty] 100] [> [- :id :qty] 2400]]]]
        (let [expected (set (rel/q db [[:from :t] [:where pred]]))
              actual (set (col/filter ct pred))]
          (is (= expected actual) (str "JIT fused mismatch for " pred)))))

    (testing "shape cache reuses compiled kernel across different scalar constants"
      (let [cache-atom @#'col/jit-expr-cache
            _ (reset! cache-atom {})
            r1 (col/filter ct [:and [> [* :price :qty] 150.0] [< :qty 15]])
            c1 (count @cache-atom)
            r2 (col/filter ct [:and [> [* :price :qty] 400.0] [< :qty 30]])
            c2 (count @cache-atom)]
        (when (jn/jit?)
          (is (= 1 c1))
          (is (= 1 c2) "varying constants should reuse the exact same shape kernel"))
        (is (= (set (rel/q db [[:from :t] [:where [:and [> [* :price :qty] 150.0] [< :qty 15]]]]))
               (set r1)))
        (is (= (set (rel/q db [[:from :t] [:where [:and [> [* :price :qty] 400.0] [< :qty 30]]]]))
               (set r2)))))

    (testing "static-binary fallback when (jolt.native/jit?) is false produces identical answers"
      (let [pred [:and [> [* :price :qty] 250.0] [< :qty 25]]
            jit-res (set (col/filter ct pred))
            nojit-res (with-redefs [jn/jit? (constantly false)]
                        (set (col/filter ct pred)))]
        (is (= jit-res nojit-res))))))

(deftest aggregates-and-int64-overflow-safety
  (let [rows (make-dataset 3000)
        db (rel/transact {} {:t rows})
        ct (col/columnize db :t)]
    (testing "whole-table O(N/1024) zone-map aggregates match rel/q"
      (let [res (col/aggregate ct {:n [:count]
                                   :qsum [:sum :qty]
                                   :qmin [:min :qty]
                                   :qmax [:max :qty]
                                   :qavg [:avg :qty]
                                   :psum [:sum :price]
                                   :pmin [:min :price]
                                   :pmax [:max :price]})
            exp-qsum (reduce + (map :qty rows))
            exp-psum (reduce + (map :price rows))]
        (is (= 3000 (:n res)))
        (is (= exp-qsum (:qsum res)))
        (is (= (apply min (map :qty rows)) (:qmin res)))
        (is (= (apply max (map :qty rows)) (:qmax res)))
        (is (< (Math/abs (- (/ (double exp-qsum) 3000.0) (:qavg res))) 1e-9))
        (is (< (Math/abs (- exp-psum (:psum res))) 1e-6))
        (is (= (apply min (map :price rows)) (:pmin res)))
        (is (= (apply max (map :price rows)) (:pmax res)))))

    (testing "filtered rowsel aggregates match rel/q"
      (let [sel (col/select-rows ct [:and [= :dept "eng"] [>= :bucket 1]])
            res (col/aggregate ct sel {:n [:count] :qsum [:sum :qty] :qmax [:max :qty] :pmin [:min :price]})
            exp-rows (rel/q db [[:from :t] [:where [= :dept "eng"] [>= :bucket 1]]])]
        (is (= (count exp-rows) (:n res)))
        (is (= (reduce + (map :qty exp-rows)) (:qsum res)))
        (is (= (apply max (map :qty exp-rows)) (:qmax res)))
        (is (= (apply min (map :price exp-rows)) (:pmin res)))))

    (testing "int64 sum overflow falls back cleanly to exact Clojure bigint sum"
      (let [huge 500000000000000000 ;; 5e17 (fits in 61-bit fixnum, 30 * 5e17 = 1.5e19 > int64 max!)
            big-rows (mapv (fn [i] {:id i :v huge :g (if (even? i) "a" "b")}) (range 40))
            bct (col/columnize-rows big-rows)
            agg (col/aggregate bct {:s [:sum :v] :mn [:min :v] :mx [:max :v]})
            grp (col/group-by bct [:g] {:s [:sum :v] :n [:count]})]
        (is (= (*' 40 huge) (:s agg)))
        (is (= huge (:mn agg)))
        (is (= huge (:mx agg)))
        (is (= #{{:g "a" :s (*' 20 huge) :n 20}
                 {:g "b" :s (*' 20 huge) :n 20}}
               (set grp)))))))

(deftest dense-direct-index-and-composite-group-by
  (let [rows (make-dataset 3000)
        db (rel/transact {} {:t rows})
        ct (col/columnize db :t)]
    (testing "single :dict group-by matches rel/q"
      (let [got (set (col/group-by ct [:dept] {:n [:count]
                                               :qsum [:sum :qty]
                                               :qmin [:min :qty]
                                               :qmax [:max :qty]}))
            exp (set (rel/q db [[:from :t] [:agg [:dept]
                                            [:n count]
                                            [:qsum [rel/sum :qty]]
                                            [:qmin [min :qty]]
                                            [:qmax [max :qty]]]]))]
        (is (= exp got))))

    (testing "single bounded :int (with negatives) group-by matches rel/q"
      (let [got (set (col/group-by ct [:tier] {:n [:count] :qsum [:sum :qty]}))
            exp (set (rel/q db [[:from :t] [:agg [:tier] [:n count] [:qsum [rel/sum :qty]]]]))]
        (is (= exp got))))

    (testing "2-column composite mixed-radix group-by matches rel/q (full and filtered)"
      (let [got (set (col/group-by ct [:dept :status] {:n [:count] :qsum [:sum :qty]}))
            exp (set (rel/q db [[:from :t] [:agg [:dept :status] [:n count] [:qsum [rel/sum :qty]]]]))
            sel (col/select-rows ct [>= :qty 20])
            got-f (set (col/group-by ct sel [:dept :tier] {:n [:count] :qsum [:sum :qty]}))
            exp-f (set (rel/q db [[:from :t] [:where [>= :qty 20]]
                                  [:agg [:dept :tier] [:n count] [:qsum [rel/sum :qty]]]]))]
        (is (= exp got))
        (is (= exp-f got-f))))

    (testing "3-column fallback group-by matches rel/q"
      (let [got (set (col/group-by ct [:dept :status :active] {:n [:count] :qsum [:sum :qty]}))
            exp (set (rel/q db [[:from :t] [:agg [:dept :status :active]
                                            [:n count] [:qsum [rel/sum :qty]]]]))]
        (is (= exp got))))))

(deftest chunk-pruned-bounded-heap-top-k
  (let [rows (make-dataset 3500)
        ct (col/columnize-rows rows)]
    (testing "top-k :asc and :desc on :int and :real (whole table & filtered)"
      (doseq [[k col-kw dir] [[10 :id :asc]
                              [10 :id :desc]
                              [15 :qty :asc]
                              [15 :qty :desc]
                              [12 :price :asc]
                              [12 :price :desc]
                              [0 :id :asc]
                              [5000 :id :asc]]]
        (let [got (col/top-k ct k col-kw dir)
              expected-vals (vec (take k (sort (if (= :desc dir) #(compare %2 %1) compare)
                                               (map col-kw rows))))]
          (is (= expected-vals (mapv col-kw got))
              (str "top-k mismatch for " [k col-kw dir]))))

      (let [sel (col/select-rows ct [= :dept "eng"])
            got (col/top-k ct sel 10 :price :desc)
            exp-vals (vec (take 10 (sort #(compare %2 %1)
                                         (map :price (filter #(= "eng" (:dept %)) rows)))))]
        (is (= exp-vals (mapv :price got)))))

    (testing "top-k with nil values follows Clojure compare (nil smallest)"
      (let [nrows [{:id 1 :v 30} {:id 2 :v nil} {:id 3 :v 10} {:id 4 :v nil} {:id 5 :v 20}]
            nct (col/columnize-rows nrows)]
        (is (= [nil nil 10] (mapv :v (col/top-k nct 3 :v :asc))))
        (is (= [30 20 10 nil] (mapv :v (col/top-k nct 4 :v :desc))))))))

(deftest native-open-addressing-hash-join
  (let [emps (make-dataset 2500)
        depts (mapv (fn [i d] {:code d :floor (inc i) :dept-id i})
                    (range) ["eng" "sales" "ops" "hr" "finance" "legal" "it" "support"])
        orders (mapv (fn [i] {:oid i :emp-id (if (zero? (mod i 10)) nil (mod (* i 3) 2600)) :amt (* 10 i)})
                     (range 4000))
        db (rel/transact {} {:emp emps :dept depts :order orders})
        ct-emp (col/columnize db :emp)
        ct-dept (col/columnize db :dept)
        ct-order (col/columnize db :order)]
    (testing ":int key join (with unmatched & nil keys, both build directions)"
      (let [got1 (set (col/join-rows ct-order ct-emp :emp-id :id))
            exp1 (set (rel/q db [[:from :order] [:join [[:from :emp]] {:emp-id :id}]]))
            got2 (set (col/join-rows ct-emp ct-order :id :emp-id))
            exp2 (set (rel/q db [[:from :emp] [:join [[:from :order]] {:id :emp-id}]]))]
        (is (= exp1 got1))
        (is (= exp2 got2))))

    (testing ":dict key join (different dictionary code orders across tables)"
      (let [got (set (col/join-rows ct-emp ct-dept :dept :code))
            exp (set (rel/q db [[:from :emp] [:join [[:from :dept]] {:dept :code}]]))]
        (is (= exp got))))

    (testing "M:N duplicate-key join and empty/no-match join"
      (let [l (col/columnize-rows [{:k 1 :a :x} {:k 1 :a :y} {:k 2 :a :z} {:k nil :a :n}])
            r (col/columnize-rows [{:k 1 :b 10} {:k 1 :b 20} {:k 3 :b 30} {:k nil :b 99}])
            got (set (col/join-rows l r :k :k))]
        (is (= #{{:k 1 :a :x :b 10} {:k 1 :a :x :b 20}
                 {:k 1 :a :y :b 10} {:k 1 :a :y :b 20}}
               got))))))

(deftest count-distinct-exact-and-hyperloglog
  (testing "exact count-distinct (dict bitset and stack-64-slot-filtered int hash)"
    (let [;; Include repeated runs to exercise the 64-slot recent-value cache
          rows (mapv (fn [i]
                       {:id i
                        :k (if (zero? (mod i 17)) nil (quot i 5))
                        :d (if (zero? (mod i 19)) nil (str "v" (mod (quot i 3) 40)))})
                     (range 2500))
          ct (col/columnize-rows rows)
          sel (col/select-rows ct [< :id 1000])]
      (is (= (count (into #{} (keep :k) rows)) (col/count-distinct ct :k)))
      (is (= (count (into #{} (keep :d) rows)) (col/count-distinct ct :d)))
      (is (= (count (into #{} (keep :k) (take 1000 rows))) (col/count-distinct ct sel :k)))
      (is (= (count (into #{} (keep :d) (take 1000 rows))) (col/count-distinct ct sel :d)))))

  (testing "HyperLogLog count-distinct-approx within accuracy bounds across scales"
    (doseq [card [50 1000 10000 40000]]
      (let [rows (mapv (fn [i] {:v (mod i card)}) (range (* 2 card)))
            ct (col/columnize-rows rows)
            est (col/count-distinct-approx ct :v)
            rel-err (/ (Math/abs (double (- est card))) (double card))]
        (is (< rel-err 0.06)
            (str "HLL estimate " est " for true card " card " exceeded 6% error (" rel-err ")"))))))
