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
                    [= :status [:_ :open]]
                    [= :active true]
                    [= :active false]
                    [< :dept "legal"]
                    [contains? #{"eng" "ops" "hr"} :dept]
                    [contains? #{:open :closed} :status]
                    [:and [= :dept "eng"] [>= :qty 20] [< :price 30.0]]
                    [:or [= :dept "eng"] [= :status [:_ :cancelled]]]
                    [:or [< :id 50] [>= :id 3450]]
                    [:not [= :dept "eng"]]
                    [:and [:or [= :dept "eng"] [= :dept "ops"]] [:not [= :active false]]]]]
        (let [expected (set (rel/q db [[:from :t] [:where pred]]))
              actual (set (col/filter ct pred))]
          (is (= expected actual) (str "filter mismatch for " pred))))
      (is (pos? (count (col/filter ct [= :status [:_ :open]]))))
      (is (pos? (count (col/filter ct [:or [= :dept "eng"] [= :status [:_ :cancelled]]])))))))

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

;; ---------------------------------------------------------------------------
;; PR #9 regression tests (TDD)

(defn- nan? [x]
  (and (number? x) (not= x x)))

(defn- norm-nan [x]
  (if (nan? x) :__nan__ x))

(deftest not-equals-preserves-nil-across-all-column-types
  (testing "minimal single-value + nil chunk on :dict"
    (let [rows [{:id 1 :d "a"} {:id 2 :d nil}]
          ct (col/columnize-rows rows)]
      (is (= [{:id 2 :d nil}] (col/filter ct [not= :d "a"])))
      (is (= (set (col/filter ct [:not [= :d "a"]]))
             (set (col/filter ct [not= :d "a"]))))))

  (testing "multi-chunk all-null, single-value+null, and mixed chunks across :int, :real, :dict, :bool"
    (let [rows (mapv (fn [i]
                       (cond
                         (< i 1024)
                         {:id i :i nil :r nil :d nil :b nil}
                         (< i 2048)
                         {:id i
                          :i (when (even? i) 5)
                          :r (when (even? i) 2.5)
                          :d (when (even? i) "a")
                          :b (when (even? i) true)}
                         :else
                         {:id i
                          :i (when (not (zero? (mod i 3))) (mod i 7))
                          :r (when (not (zero? (mod i 3))) (+ 0.5 (double (mod i 5))))
                          :d (when (not (zero? (mod i 3))) (nth ["a" "b" "c"] (mod i 3)))
                          :b (when (not (zero? (mod i 3))) (even? i))}))
                     (range 2500))
          db (rel/transact {} {:t rows})
          ct (col/columnize db :t)]
      (doseq [pred [[not= :i 5]
                    [not= :i 1.5]
                    [not= :i 5.0]
                    [not= :r 2.5]
                    [not= :d "a"]
                    [not= :b true]
                    [not= :b false]]]
        (let [exp (set (rel/q db [[:from :t] [:where pred]]))
              got (set (col/filter ct pred))
              not-eq (set (col/filter ct [:not [= (nth pred 1) (nth pred 2)]]))]
          (is (= exp got) (str "not= mismatch vs rel/q for " pred))
          (is (= not-eq got) (str "not= mismatch vs [:not [= ...]] for " pred))))

      (testing "refinement path (fl=1 and fl=2) preserves nil on not="
        (doseq [pred [[:and [>= :id 0] [not= :i 5]]
                      [:and [>= :id 0] [not= :r 2.5]]
                      [:and [>= :id 0] [not= :d "a"]]
                      [:and [>= :id 0] [not= :b true]]
                      [:and [> :id 500] [not= :i 5]]
                      [:and [> :id 500] [not= :r 2.5]]
                      [:and [> :id 1500] [not= :i 5]]
                      [:and [> :id 1500] [not= :d "a"]]]]
          (is (= (set (rel/q db [[:from :t] [:where pred]]))
                 (set (col/filter ct pred)))
              (str "refine mismatch for " pred)))))))

(deftest nan-handling-in-real-zonemaps-filters-aggregates-and-topk
  (let [rows (mapv (fn [i]
                     (cond
                       ;; Chunk 0: all NaN
                       (< i 1024) {:id i :r ##NaN}
                       ;; Chunk 1: mixed finite + NaN
                       (< i 2048) {:id i :r (if (zero? (mod i 10)) ##NaN (double (mod i 10)))}
                       ;; Chunk 2: finite + nil + NaN
                       (< i 3072) {:id i :r (cond
                                              (zero? (mod i 11)) nil
                                              (zero? (mod i 13)) ##NaN
                                              :else (+ 10.0 (double (mod i 5))))}
                       ;; Chunk 3: clean finite
                       :else {:id i :r (+ 20.0 (double (mod i 10)))}))
                   (range 4096))
        ct (col/columnize-rows rows)]
    (testing "zm-has-nan tracks NaN per chunk"
      (let [zhn ^longs (get-in ct [:columns :r :zm-has-nan])]
        (is (some? zhn))
        (is (= [1 1 1 0] (mapv #(aget zhn %) (range 4))))))

    (testing "IEEE 754 filter semantics on :real with NaN (standalone and refined)"
      (doseq [[op-fn op-sym] [[= '=] [not= 'not=] [< '<] [<= '<=] [> '>] [>= '>=]]
              rhs [5.0 25.0 ##NaN]]
        (let [exp-ids (set (keep (fn [row]
                                   (let [v (:r row)]
                                     (when (if (nil? v)
                                             (= op-fn not=)
                                             (op-fn v rhs))
                                       (:id row))))
                                 rows))
              got-ids (set (map :id (col/filter ct [op-fn :r rhs])))
              got-ref-ids (set (map :id (col/filter ct [:and [>= :id 0] [op-fn :r rhs]])))]
          (is (= exp-ids got-ids) (str "filter NaN mismatch for " op-sym " " rhs))
          (is (= exp-ids got-ref-ids) (str "refine NaN mismatch for " op-sym " " rhs)))))

    (testing "aggregates with NaN are order-independent on whole-chunk and partial-chunk paths"
      (let [ct-a (col/columnize-rows [{:id 0 :r 10.0} {:id 1 :r ##NaN}])
            ct-b (col/columnize-rows [{:id 0 :r ##NaN} {:id 1 :r 10.0}])
            agg-a (col/aggregate ct-a {:s [:sum :r] :mn [:min :r] :mx [:max :r]})
            agg-b (col/aggregate ct-b {:s [:sum :r] :mn [:min :r] :mx [:max :r]})
            ;; Partial-chunk (fl == 2) via filtering out one row from a 3-row chunk
            ct-p1 (col/columnize-rows [{:id 0 :r 10.0} {:id 1 :r ##NaN} {:id 2 :r 99.0}])
            ct-p2 (col/columnize-rows [{:id 0 :r ##NaN} {:id 1 :r 10.0} {:id 2 :r 99.0}])
            sel1 (col/select-rows ct-p1 [< :id 2])
            sel2 (col/select-rows ct-p2 [< :id 2])
            pagg-1 (col/aggregate ct-p1 sel1 {:s [:sum :r] :mn [:min :r] :mx [:max :r]})
            pagg-2 (col/aggregate ct-p2 sel2 {:s [:sum :r] :mn [:min :r] :mx [:max :r]})
            ;; All-NaN chunk
            sel-nan (col/select-rows ct [< :id 1024])
            agg-nan (col/aggregate ct sel-nan {:c [:count :r] :s [:sum :r] :mn [:min :r] :mx [:max :r]})
            ;; Clean finite chunk
            sel-clean (col/select-rows ct [>= :id 3072])
            agg-clean (col/aggregate ct sel-clean {:mn [:min :r] :mx [:max :r]})]
        (is (= (mapv norm-nan [(:s agg-a) (:mn agg-a) (:mx agg-a)])
               (mapv norm-nan [(:s agg-b) (:mn agg-b) (:mx agg-b)])))
        (is (nan? (:s agg-a)))
        (is (= (mapv norm-nan [(:s pagg-1) (:mn pagg-1) (:mx pagg-1)])
               (mapv norm-nan [(:s pagg-2) (:mn pagg-2) (:mx pagg-2)])))
        (is (nan? (:s pagg-1)))
        (is (= 1024 (:c agg-nan)))
        (is (nan? (:s agg-nan)))
        (is (nan? (:mn agg-nan)))
        (is (nan? (:mx agg-nan)))
        (is (= 20.0 (:mn agg-clean)))
        (is (= 29.0 (:mx agg-clean)))))

    (testing "top-k with NaN matches Clojure Double/compare order (NaN greatest, nil smallest)"
      (let [small [{:id 0 :r 10.0} {:id 1 :r ##NaN} {:id 2 :r nil}
                   {:id 3 :r ##Inf} {:id 4 :r -5.0} {:id 5 :r ##NaN}]
            sct (col/columnize-rows small)]
        (is (= [nil -5.0 10.0 ##Inf :__nan__ :__nan__]
               (mapv (comp norm-nan :r) (col/top-k sct 6 :r :asc))))
        (is (= [:__nan__ :__nan__ ##Inf 10.0 -5.0 nil]
               (mapv (comp norm-nan :r) (col/top-k sct 6 :r :desc)))))
      ;; Multi-chunk: NaN in chunk 2 must NOT be pruned away in :desc!
      (let [mc-rows (mapv (fn [i]
                            {:id i
                             :r (cond
                                  (= i 2100) ##NaN
                                  (= i 2200) ##NaN
                                  :else (double i))})
                          (range 2500))
            mct (col/columnize-rows mc-rows)
            desc-top (col/top-k mct 5 :r :desc)
            asc-top (col/top-k mct 5 :r :asc)]
        (is (= [:__nan__ :__nan__ 2499.0 2498.0 2497.0]
               (mapv (comp norm-nan :r) desc-top)))
        (is (= [0.0 1.0 2.0 3.0 4.0]
               (mapv (comp norm-nan :r) asc-top)))))))

(deftest columnize-rows-full-key-scan
  (testing "schemaless discovers sparse column appearing at row >= 64"
    (let [rows (mapv (fn [i]
                       (if (= i 75) {:id i :late-col "found"} {:id i}))
                     (range 100))
          ct (col/columnize-rows rows)]
      (is (contains? (:columns ct) :late-col))
      (is (= [{:id 75 :late-col "found"}] (col/filter ct [some? :late-col])))))

  (testing "with col-types discovers extra column appearing at row >= 1"
    (let [rows [{:id 0} {:id 1} {:id 2} {:id 3 :extra "present"} {:id 4}]
          ct (col/columnize-rows rows {:id :int})]
      (is (contains? (:columns ct) :extra))
      (is (= [{:id 3 :extra "present"}] (col/filter ct [= :extra "present"]))))))

(deftest escaped-constants-in-filters-and-contains
  (let [rows (make-dataset 200)
        db (rel/transact {} {:t rows})
        ct (col/columnize db :t)]
    (doseq [pred [[= :status [:_ :open]]
                  [= [:_ :open] :status]
                  [not= :status [:relatum.engine/esc :open]]
                  [contains? [:_ #{:open :closed}] :status]
                  [contains? [:relatum.engine/esc #{:open :closed}] :status]]]
      (let [exp (set (rel/q db [[:from :t] [:where pred]]))
            got (set (col/filter ct pred))]
        (is (pos? (count exp)) (str "expected non-empty matches for " pred))
        (is (= exp got) (str "escaped const mismatch for " pred))))))

(deftest select-rows-bare-keywords-empty-and-fallthrough-and-expr-fallback
  (testing "bare keyword filters by Clojure truthiness across all column kinds"
    (let [rows [{:id 0 :b true  :i 0   :r 0.0 :d ""  :o 0}
                {:id 1 :b false :i nil :r nil :d nil :o false}
                {:id 2 :b nil   :i 5   :r 1.5 :d "x" :o nil}
                {:id 3 :b true  :i -1  :r 2.0 :d "y" :o "ok"}]
          db (rel/transact {} {:t rows})
          ct (col/columnize-rows rows {:b :bool :i :int :r :real :d :dict :o :obj})]
      (doseq [kw [:b :i :r :d :o :missing]]
        (is (= (set (rel/q db [[:from :t] [:where kw]]))
               (set (col/filter ct kw)))
            (str "bare keyword mismatch for " kw))
        ;; With non-nil in-sel
        (is (= (set (rel/q db [[:from :t] [:where [:and [>= :id 1] kw]]]))
               (set (col/filter ct [:and [>= :id 1] kw])))
            (str "refined bare keyword mismatch for " kw)))))

  (testing "empty [:and] and [] return all / existing rows"
    (let [rows (make-dataset 20)
          ct (col/columnize-rows rows)
          sel (col/select-rows ct [< :id 5])]
      (is (= 20 (:count (col/select-rows ct [:and]))))
      (is (= 20 (:count (col/select-rows ct []))))
      (is (= 5 (:count (col/select-rows ct sel [:and]))))
      (is (= 5 (:count (col/select-rows ct sel []))))))

  (testing "compound-arithmetic-expr? falls through to :and/:or/:not decomposition when JIT returns nil"
    (let [rows (mapv (fn [i]
                       {:id i
                        :dept (nth ["alpha" "beta" "ops" "sales"] (mod i 4))
                        :nullable-x (when (even? i) i)
                        :price (+ 5.0 (double (mod i 20)))
                        :qty (inc (mod i 15))})
                     (range 200))
          db (rel/transact {} {:t rows})
          ct (col/columnize db :t)]
      (doseq [pred [[:and [< :dept "m"] [> [* :price :qty] 100.0]]
                    [:and [> :nullable-x 0] [> [* :price :qty] 50.0]]]]
        (is (= (set (rel/q db [[:from :t] [:where pred]]))
               (set (col/filter ct pred)))
            (str "mixed compound expr mismatch for " pred)))))

  (testing "fallback evaluator supports relatum.engine.expr forms (:?, :if, :%, :_)"
    (let [rows [{:id 0 :a 10 :b 2 :status :open :active true}
                {:id 1 :a nil :b 5 :status :closed :active false}
                {:id 2 :a 3 :b 1 :status :open :active false}]
          db (rel/transact {} {:t rows})
          ct (col/columnize db :t)]
      (doseq [pred [[:? > :a 5]
                    [:if :active [= :status [:_ :open]] [> :b 3]]
                    [= [count :%] 5]]]
        (is (= (set (rel/q db [[:from :t] [:where pred]]))
               (set (col/filter ct pred)))
            (str "expr fallback mismatch for " pred))))))

(deftest numeric-semantics-and-jit-aot-parity
  (testing "JIT integer overflow falls back cleanly without throwing"
    (let [rows [{:id 0 :a 5000000000 :b 5000000000}
                {:id 1 :a -5000000000 :b 5000000000}
                {:id 2 :a 10 :b 20}]
          db (rel/transact {} {:t rows})
          ct (col/columnize db :t)
          pred [> [* :a :b] 0]
          exp (set (rel/q db [[:from :t] [:where pred]]))]
      (is (= exp (set (col/filter ct pred))))
      (is (= exp (with-redefs [jn/jit? (constantly false)]
                   (set (col/filter ct pred)))))))

  (testing "int/int division and mixed int/real equality preserve Clojure semantics in JIT & AOT"
    (let [rows-nz [{:id 0 :a 1 :b 2 :r 1.0}
                   {:id 1 :a 2 :b 1 :r 2.0}
                   {:id 2 :a 3 :b 2 :r 3.0}]
          db-nz (rel/transact {} {:t rows-nz})
          ct-nz (col/columnize db-nz :t)
          rows [{:id 0 :a 1 :b 2 :r 1.0}
                {:id 1 :a 2 :b 0 :r 2.0}
                {:id 2 :a 3 :b 2 :r 3.0}]
          db (rel/transact {} {:t rows})
          ct (col/columnize db :t)]
      (let [pred [= [/ :a :b] 1/2]
            exp (set (rel/q db-nz [[:from :t] [:where pred]]))]
        (is (= exp (set (col/filter ct-nz pred))) (str "JIT mismatch for " pred))
        (is (= exp (with-redefs [jn/jit? (constantly false)]
                     (set (col/filter ct-nz pred))))
            (str "AOT fallback mismatch for " pred)))
      (doseq [pred [[:or [= :b 0] [> [/ :a :b] 1]]
                    [= [+ :a 0] :r]
                    [not= [+ :a 0] :r]]]
        (let [exp (set (rel/q db [[:from :t] [:where pred]]))]
          (is (= exp (set (col/filter ct pred))) (str "JIT mismatch for " pred))
          (is (= exp (with-redefs [jn/jit? (constantly false)]
                       (set (col/filter ct pred))))
              (str "AOT fallback mismatch for " pred))))))

  (testing ":real vs int/ratio equality and out-of-exact-double-range ordered comparisons"
    (let [rows [{:id 0 :r 1.0}
                {:id 1 :r 0.5}
                {:id 2 :r 2.0}
                {:id 3 :r 9007199254740992.0}
                {:id 4 :r 9007199254740994.0}
                {:id 5 :r nil}]
          db (rel/transact {} {:t rows})
          ct (col/columnize db :t)]
      (doseq [[op _ rhs :as pred] [[= :r 1]
                                   [not= :r 1]
                                   [= :r 1/2]
                                   [not= :r 1/2]
                                   [< :r 9007199254740993]
                                   [> :r 9007199254740993]
                                   [> :r 3/2]
                                   [<= :r 3/2]]]
        (let [expected (if (or (= op =) (= op not=))
                         (set (rel/q db [[:from :t] [:where pred]]))
                         (set (filter #(let [v (:r %)] (and (some? v) (op v rhs))) rows)))]
          (is (= expected
                 (set (col/filter ct pred)))
              (str ":real vs int/ratio mismatch for " pred))))))

  (testing ":int vs out-of-fixnum BigInt rhs does not throw and preserves nil semantics"
    (let [rows [{:id 0 :i -10} {:id 1 :i 0} {:id 2 :i 42} {:id 3 :i nil}]
          db (rel/transact {} {:t rows})
          ct (col/columnize db :t)]
      (doseq [rhs [100000000000000000000N -100000000000000000000N]
              op [= not= < <= > >=]]
        (let [pred [op :i rhs]
              expected (if (or (= op =) (= op not=))
                         (set (rel/q db [[:from :t] [:where pred]]))
                         (set (filter #(let [v (:i %)] (and (some? v) (op v rhs))) rows)))]
          (is (= expected
                 (set (col/filter ct pred)))
              (str ":int vs BigInt mismatch for " pred))))))

  (testing ":obj ordered comparisons skip nil rows while not= preserves nil"
    (let [rows [{:id 0 :big 100000000000000000000N}
                {:id 1 :big 5}
                {:id 2 :big 10}
                {:id 3 :big nil}]
          ct (col/columnize-rows rows)]
      (is (= :obj (get-in ct [:columns :big :kind])))
      (is (= #{1} (set (map :id (col/filter ct [< :big 10])))))
      (is (= #{1 2} (set (map :id (col/filter ct [<= :big 10])))))
      (is (= #{0} (set (map :id (col/filter ct [> :big 10])))))
      (is (= #{0 2} (set (map :id (col/filter ct [>= :big 10])))))
      (is (= #{2} (set (map :id (col/filter ct [= :big 10])))))
      (is (= #{0 1 3} (set (map :id (col/filter ct [not= :big 10]))))))))

(deftest dense-group-by-count-on-non-numeric-and-missing-columns
  (let [rows [{:id 0 :g "a" :g2 :x :d-nn "p" :d-n "u" :b-nn true  :b-n false :o-nn {:a 1} :o-n {:x 1}}
              {:id 1 :g "a" :g2 :x :d-nn "q" :d-n nil :b-nn false :b-n nil   :o-nn {:a 2} :o-n nil}
              {:id 2 :g "a" :g2 :y :d-nn "r" :d-n "v" :b-nn true  :b-n true  :o-nn {:a 3} :o-n {:x 2}}
              {:id 3 :g "b" :g2 :x :d-nn "s" :d-n nil :b-nn false :b-n nil   :o-nn {:a 4} :o-n nil}
              {:id 4 :g "b" :g2 :y :d-nn "t" :d-n nil :b-nn false :b-n false :o-nn {:a 5} :o-n {:x 3}}]
        ct (col/columnize-rows rows)
        aggs {:rc [:count]
              :dnn [:count :d-nn]
              :dn [:count :d-n]
              :bnn [:count :b-nn]
              :bn [:count :b-n]
              :onn [:count :o-nn]
              :on [:count :o-n]
              :miss [:count :no-such-col]}]
    (testing "1-column dense group-by counts non-numeric and missing columns"
      (let [res (into {} (map (juxt :g identity)) (col/group-by ct [:g] aggs))]
        (is (= {:g "a" :rc 3 :dnn 3 :dn 2 :bnn 3 :bn 2 :onn 3 :on 2 :miss 0}
               (get res "a")))
        (is (= {:g "b" :rc 2 :dnn 2 :dn 0 :bnn 2 :bn 1 :onn 2 :on 1 :miss 0}
               (get res "b")))))

    (testing "2-column composite dense group-by counts non-numeric and missing columns"
      (let [res (into {} (map (juxt (juxt :g :g2) identity)) (col/group-by ct [:g :g2] aggs))]
        (is (= {:g "a" :g2 :x :rc 2 :dnn 2 :dn 1 :bnn 2 :bn 1 :onn 2 :on 1 :miss 0}
               (get res ["a" :x])))
        (is (= {:g "b" :g2 :x :rc 1 :dnn 1 :dn 0 :bnn 1 :bn 0 :onn 1 :on 0 :miss 0}
               (get res ["b" :x])))))

    (testing "filtered dense group-by counts non-numeric and missing columns"
      (let [sel (col/select-rows ct [>= :id 1])
            res (into {} (map (juxt :g identity)) (col/group-by ct sel [:g] aggs))]
        (is (= {:g "a" :rc 2 :dnn 2 :dn 1 :bnn 2 :bn 1 :onn 2 :on 1 :miss 0}
               (get res "a")))
        (is (= {:g "b" :rc 2 :dnn 2 :dn 0 :bnn 2 :bn 1 :onn 2 :on 1 :miss 0}
               (get res "b")))))))

(deftest bool-whole-table-count-distinct
  (let [ct-true (col/columnize-rows [{:id 0 :b true} {:id 1 :b true}])
        ct-false (col/columnize-rows [{:id 0 :b false} {:id 1 :b false}])
        ct-nil (col/columnize-rows [{:id 0 :b nil} {:id 1 :b nil}] {:b :bool})
        ct-true-nil (col/columnize-rows [{:id 0 :b true} {:id 1 :b nil}])
        ct-false-nil (col/columnize-rows [{:id 0 :b false} {:id 1 :b nil}])
        ct-both (col/columnize-rows [{:id 0 :b true} {:id 1 :b false} {:id 2 :b nil}])
        ct-empty (col/columnize-rows [] {:b :bool})]
    (is (= 1 (col/count-distinct ct-true :b)))
    (is (= 1 (col/count-distinct ct-false :b)))
    (is (= 0 (col/count-distinct ct-nil :b)))
    (is (= 1 (col/count-distinct ct-true-nil :b)))
    (is (= 1 (col/count-distinct ct-false-nil :b)))
    (is (= 2 (col/count-distinct ct-both :b)))
    (is (= 0 (col/count-distinct ct-empty :b)))
    (let [sel (col/select-rows ct-both [= :b true])]
      (is (= 1 (col/count-distinct ct-both sel :b))))
    (is (= #{{:b true :c 1} {:b false :c 1} {:b nil :c 1}}
           (set (col/group-by ct-both [:b] {:c [:count]})))
        "dense group-by on :bool remains intact with :card 2")))

(deftest aggregate-count-on-non-comparable-obj-and-mixed-dict
  (testing ":obj maps and sets with [:count :col] do not call compare or +'"
    (let [ct-maps (col/columnize-rows [{:id 0 :m {:a 1}} {:id 1 :m {:a 2}} {:id 2 :m nil}])
          ct-sets (col/columnize-rows [{:id 0 :s #{1}} {:id 1 :s #{2 3}}])]
      (is (= {:c 2} (col/aggregate ct-maps {:c [:count :m]})))
      (is (= {:c 1} (col/aggregate ct-maps (col/select-rows ct-maps [> :id 0]) {:c [:count :m]})))
      (is (= {:c 2} (col/aggregate ct-sets {:c [:count :s]})))))

  (testing "mixed string+keyword :dict with [:count :col] does not throw ClassCastException"
    (let [ct-mixed (col/columnize-rows [{:id 0 :k "a"} {:id 1 :k :b} {:id 2 :k nil}])]
      (is (= :dict (get-in ct-mixed [:columns :k :kind])))
      (is (= {:c 2} (col/aggregate ct-mixed {:c [:count :k]})))
      (is (= {:c 1} (col/aggregate ct-mixed (col/select-rows ct-mixed [> :id 0]) {:c [:count :k]})))))

  (testing "comparable :dict and numeric :obj aggregates remain exact"
    (let [ct-str (col/columnize-rows [{:k "b"} {:k "a"} {:k "c"} {:k nil}])
          ct-big (col/columnize-rows [{:v 100000000000000000000N}
                                      {:v 200000000000000000000N}
                                      {:v nil}])]
      (is (= {:c 3 :mn "a" :mx "c"}
             (col/aggregate ct-str {:c [:count :k] :mn [:min :k] :mx [:max :k]})))
      (is (= {:c 2
              :s 300000000000000000000N
              :mn 100000000000000000000N
              :mx 200000000000000000000N}
             (col/aggregate ct-big {:c [:count :v] :s [:sum :v] :mn [:min :v] :mx [:max :v]}))))))

(deftest hll-and-hash-i64-multiples-of-2-pow-30-plus-1
  (let [step (+ 1 (bit-shift-left 1 30))
        vals-1000 (mapv (fn [i] (* (long i) step)) (range 1000))
        rows (into [] (mapcat (fn [v] [{:v v} {:v v}])) vals-1000)
        ct (col/columnize-rows rows)
        est (col/count-distinct-approx ct :v)
        exact (col/count-distinct ct :v)]
    (is (<= 900 est 1100)
        (str "HLL estimate on 1,000 multiples of 2^30+1 should be within 10% of 1000, got " est))
    (is (= 1000 exact))
    (let [ct-l (col/columnize-rows (mapv (fn [v] {:v v :l 1}) vals-1000))
          ct-r (col/columnize-rows (mapv (fn [v] {:v v :r 2}) vals-1000))]
      (is (= 1000 (count (col/join-rows ct-l ct-r :v :v)))))))

(deftest join-rows-dedup-groupby-fallback-and-columnize-cache
  (testing "join-rows deduplicates narrowing joins to match Relatum :join set semantics"
    (let [lrows [{:a 1 :b 1} {:a 1 :b 2}]
          rrows [{:a 1 :b 99}]
          db (rel/transact {} {:l lrows :r rrows})
          expected (rel/q db [[:from :l] [:join :r {:a :a}]])
          ct-l (col/columnize db :l)
          ct-r (col/columnize db :r)
          actual (col/join-rows ct-l ct-r :a :a)]
      (is (= [{:a 1 :b 99}] actual))
      (is (= (set expected) (set actual)))))

  (testing "3-column group-by fallback preserves :real 0.0 vs :int 0 and handles non-comparable :obj"
    (let [rows [{:g1 "a" :g2 "x" :g3 1 :r 1.5 :i 10 :m {:k 1} :d "u"}
                {:g1 "a" :g2 "x" :g3 1 :r 2.5 :i 20 :m {:k 2} :d "u"}
                {:g1 "b" :g2 "y" :g3 2 :r nil :i nil :m {:k 3} :d "v"}
                {:g1 "b" :g2 "y" :g3 2 :r nil :i nil :m nil    :d "w"}]
          ct (col/columnize-rows rows)
          res (into {} (map (juxt (juxt :g1 :g2 :g3) identity))
                    (col/group-by ct [:g1 :g2 :g3]
                                  {:rsum [:sum :r]
                                   :isum [:sum :i]
                                   :mcnt [:count :m]
                                   :dcd [:count-distinct :d]}))
          b-row (get res ["b" "y" 2])]
      (is (= 4.0 (:rsum (get res ["a" "x" 1]))))
      (is (= 30 (:isum (get res ["a" "x" 1]))))
      (is (= 2 (:mcnt (get res ["a" "x" 1]))))
      (is (= 1 (:dcd (get res ["a" "x" 1]))))
      (is (double? (:rsum b-row)))
      (is (= 0.0 (:rsum b-row)))
      (is (int? (:isum b-row)))
      (is (= 0 (:isum b-row)))
      (is (= 1 (:mcnt b-row)))
      (is (= 2 (:dcd b-row)))))

  (testing "columnize-cache keys by [table-name sort-col], checks schema, and caps at 64 entries"
    (col/clear-cache!)
    (let [db {:t #{{:id 2 :v 20} {:id 1 :v 10}}
              [:t :id] #{{:id 99 :v 990}}}
          ct-sorted (col/columnize db :t {:sort-by :id})
          ct-vec-name (col/columnize db [:t :id])]
      (is (not (identical? ct-sorted ct-vec-name)))
      (is (= [1 2] (mapv :id (:rows ct-sorted))))
      (is (= [99] (mapv :id (:rows ct-vec-name)))))

    (col/clear-cache!)
    (s/forget :cache-schema-t)
    (try
      (s/create-table* :cache-schema-t [[:id :int :primary :key] [:v :int]])
      (let [db (rel/transact {} {:cache-schema-t [{:id 1 :v nil}]})
            ct1 (col/columnize db :cache-schema-t)]
        (is (= :int (get-in ct1 [:columns :v :kind])))
        (s/create-table* :cache-schema-t [[:id :int :primary :key] [:v :real]])
        (let [ct2 (col/columnize db :cache-schema-t)]
          (is (not (identical? ct1 ct2)))
          (is (= :real (get-in ct2 [:columns :v :kind]))))
        (s/forget :cache-schema-t)
        (let [ct3 (col/columnize db :cache-schema-t)]
          (is (= :obj (get-in ct3 [:columns :v :kind])))))
      (finally
        (s/forget :cache-schema-t)))

    (col/clear-cache!)
    (let [db (reduce (fn [d i]
                       (assoc d (keyword (str "cap-t-" i)) #{{:id i}}))
                     {} (range 70))]
      (dotimes [i 70]
        (col/columnize db (keyword (str "cap-t-" i))))
      (is (<= (count @@#'col/columnize-cache) 64)))))
