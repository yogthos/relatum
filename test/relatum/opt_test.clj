(ns relatum.opt-test
  "Tests for Rayforce-inspired query engine optimizations:
   - cold joins (build smaller side, right-overwrites-left, nil non-matching, self-join, dedup)
   - direct cold index lookups in qraw (unique/hash/btree, composite prefix, drifted maps)
   - O(N log K) bounded-heap top-K for cold :sort-limit"
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [relatum.engine :as rel]
            [relatum.engine.dataflow :as dataflow]))

(deftest cold-join-semantics-and-edge-cases
  (let [small [{:id 1 :k "a" :v :from-small}
               {:id 2 :k "b" :v :from-small}
               {:id 3 :k nil :v :nil-small}]
        large (mapv (fn [i] {:rid i :k (case (mod i 3) 0 "a" 1 "c" "b") :v :from-large})
                    (range 20))
        db (rel/transact {} {:small small :large large})]
    (testing "inner join builds left when left < right and still lets right overwrite left"
      (let [q [[:from :small] [:join [[:from :large]] {:k :k}]]
            cold (set (rel/q db q))
            mat (set (rel/q (rel/mat db q) q))]
        (is (= mat cold))
        (is (every? #(= :from-large (:v %)) cold))
        (is (not-any? #(nil? (:k %)) cold))))

    (testing "inner join builds right when right < left and lets right overwrite left"
      (let [q [[:from :large] [:join [[:from :small]] {:k :k}]]
            cold (set (rel/q db q))
            mat (set (rel/q (rel/mat db q) q))]
        (is (= mat cold))
        (is (every? #(= :from-small (:v %)) cold))
        (is (not-any? #(nil? (:k %)) cold))))

    (testing "left join preserves unmatched and nil-key rows"
      (let [q1 [[:from :small] [:left-join [[:from :large]] {:k :k}]]
            q2 [[:from :large] [:left-join [[:from :small]] {:k :k}]]]
        (is (= (set (rel/q (rel/mat db q1) q1)) (set (rel/q db q1))))
        (is (= (set (rel/q (rel/mat db q2) q2)) (set (rel/q db q2))))
        (is (some #(and (= 3 (:id %)) (nil? (:rid %))) (rel/q db q1)))))

    (testing "empty right / empty left"
      (let [db2 (rel/transact db {:empty []})]
        (is (nil? (rel/q db2 [[:from :small] [:join [[:from :empty]] {:k :k}]])))
        (is (nil? (rel/q db2 [[:from :empty] [:join [[:from :small]] {:k :k}]])))
        (is (= (set small)
               (set (rel/q db2 [[:from :small] [:left-join [[:from :empty]] {:k :k}]]))))
        (is (nil? (rel/q db2 [[:from :empty] [:left-join [[:from :small]] {:k :k}]])))))

    (testing "empty join clause {} produces Cartesian product"
      (let [db2 (rel/transact {} {:a [{:x 1} {:x 2}] :b [{:y 10} {:y 20}]})
            q [[:from :a] [:join [[:from :b]] {}]]]
        (is (= (set (rel/q (rel/mat db2 q) q)) (set (rel/q db2 q))))
        (is (= 4 (count (rel/q db2 q))))))

    (testing "multi-key join and partial-nil non-matching"
      (let [db2 (rel/transact {}
                              {:l [{:a 1 :b 2 :lv :ok}
                                   {:a 1 :b nil :lv :nil-b}
                                   {:a 2 :b 3 :lv :miss}]
                               :r [{:x 1 :y 2 :rv :hit}
                                   {:x 1 :y nil :rv :nil-y}
                                   {:x 2 :y 4 :rv :miss}]})
            qi [[:from :l] [:join [[:from :r]] {:a :x :b :y}]]
            ql [[:from :l] [:left-join [[:from :r]] {:a :x :b :y}]]]
        (is (= #{{:a 1 :b 2 :x 1 :y 2 :lv :ok :rv :hit}} (set (rel/q db2 qi))))
        (is (= (set (rel/q (rel/mat db2 qi) qi)) (set (rel/q db2 qi))))
        (is (= (set (rel/q (rel/mat db2 ql) ql)) (set (rel/q db2 ql))))))

    (testing "self-join"
      (let [db2 (rel/transact {} {:nodes [{:id 1 :parent nil :name "root"}
                                          {:id 2 :parent 1 :name "child"}
                                          {:id 3 :parent 2 :name "leaf"}]})
            q [[:from :nodes]
               [:join [[:from :nodes] [:select [:pid :id] [:pname :name]]] {:parent :pid}]]]
        (is (= (set (rel/q (rel/mat db2 q) q)) (set (rel/q db2 q))))
        (is (= #{{:id 2 :parent 1 :name "child" :pid 1 :pname "root"}
                 {:id 3 :parent 2 :name "leaf" :pid 2 :pname "child"}}
               (set (rel/q db2 q))))))

    (testing "narrowing join deduplicates colliding output rows"
      (let [db2 (rel/transact {} {:l [{:a 1 :b 1} {:a 1 :b 2}]
                                  :r [{:a 1 :b 99}]})
            q [[:from :l] [:join [[:from :r]] {:a :a}]]]
        (is (= #{{:a 1 :b 99}} (set (rel/q db2 q))))
        (is (= 1 (count (rel/q db2 q))))))

    (testing "join after rel/env extend works cleanly"
      (let [db2 (rel/transact {} {:l [{:k 1 :v :a}] :r [{:rk 2 :w :b}]})
            db2 (rel/with-env db2 {:delta 1})
            q [[:from :l]
               [:extend [:k2 [+ :k [rel/env :delta]]]]
               [:join [[:from :r]] {:k2 :rk}]]]
        (is (= #{{:k 1 :k2 2 :rk 2 :v :a :w :b}} (set (rel/q db2 q))))))))

(deftest direct-cold-index-lookup-edge-cases
  (let [rows [{:id 1 :dept "eng" :lvl 1 :sal 100}
              {:id 2 :dept "eng" :lvl 2 :sal 200}
              {:id 3 :dept "ops" :lvl 1 :sal 150}
              {:id 4 :dept nil   :lvl 1 :sal 50}]
        db (-> (rel/transact {} {:emp rows})
               (rel/mat [[:from :emp] [:unique :id]])
               (rel/mat [[:from :emp] [:hash :dept :lvl]])
               (rel/mat [[:from :emp] [:btree :sal]]))]
    (testing "unique lookup hit and miss"
      (is (= [{:id 2 :dept "eng" :lvl 2 :sal 200}]
             (vec (rel/q db [[:from :emp] [:where [= :id 2]]]))))
      (is (nil? (rel/q db [[:from :emp] [:where [= :id 999]]]))))

    (testing "composite hash leading-column prefix and nil key lookup"
      (is (= #{{:id 1 :dept "eng" :lvl 1 :sal 100}
               {:id 2 :dept "eng" :lvl 2 :sal 200}}
             (set (rel/q db [[:from :emp] [:where [= :dept "eng"]]]))))
      (is (= #{{:id 4 :dept nil :lvl 1 :sal 50}}
             (set (rel/q db [[:from :emp] [:where [= :dept nil]]])))))

    (testing "btree equality lookup"
      (is (= #{{:id 3 :dept "ops" :lvl 1 :sal 150}}
             (set (rel/q db [[:from :emp] [:where [= :sal 150]]])))))

    (testing "chained read-only steps after direct lookup"
      (let [q [[:from :emp]
               [:where [= :dept "eng"]]
               [:extend [:bonus [* :sal 2]]]
               [:select :id :bonus]
               [:sort-limit 1 [:bonus :desc]]]]
        (is (= [{:id 2 :bonus 400}] (vec (rel/q db q))))
        (is (= (vec (rel/q (rel/mat db q) q)) (vec (rel/q db q))))))

    (testing "plain unindexed map db (no graph) still works accurately"
      (let [plain {:emp rows}]
        (is (= #{{:id 1 :dept "eng" :lvl 1 :sal 100}}
               (set (rel/q plain [[:from :emp] [:where [= :id 1]]]))))))))

(deftest cold-sort-limit-bounded-top-k
  (let [rows (mapv (fn [i] {:id i :g (mod i 7) :score (mod (* i 37) 101)}) (range 250))
        db (rel/transact {} {:t rows})]
    (testing "single-key asc and desc match materialized :sort-limit"
      (doseq [q [[[:from :t] [:sort-limit 5 [:score :asc] [:id :asc]]]
                 [[:from :t] [:sort-limit 5 [:score :desc] [:id :asc]]]
                 [[:from :t] [:sort-limit 10 [:g :asc] [:score :desc] [:id :asc]]]
                 [[:from :t] [:where [>= :score 50]] [:sort-limit 7 [:score :desc] [:id :asc]]]]]
        (is (= (vec (rel/q (rel/mat db q) q))
               (vec (rel/q db q)))
            (str "mismatch for " q))))

    (testing "edge limits: 0, negative, larger than table, huge n"
      (is (nil? (rel/q db [[:from :t] [:sort-limit 0 [:id :asc]]])))
      (is (nil? (rel/q db [[:from :t] [:sort-limit -5 [:id :asc]]])))
      (is (= 250 (count (rel/q db [[:from :t] [:sort-limit 10000000 [:id :asc]]]))))
      (is (nil? (rel/q (rel/transact {} {:empty []}) [[:from :empty] [:sort-limit 5 [:id :asc]]]))))

    (testing "nil sort keys sort first in ascending and last in descending"
      (let [db2 (rel/transact {} {:t [{:id 1 :k 10} {:id 2 :k nil} {:id 3 :k 5}]})]
        (is (= [2 3] (mapv :id (rel/q db2 [[:from :t] [:sort-limit 2 [:k :asc]]]))))
        (is (= [1 3] (mapv :id (rel/q db2 [[:from :t] [:sort-limit 2 [:k :desc]]]))))))

    (testing "where with rel/env followed by sort-limit falls back cleanly"
      (let [db2 (rel/with-env (rel/transact {} {:t [{:id 1 :v 10} {:id 2 :v 30} {:id 3 :v 20}]})
                              {:min-v 15})
            q [[:from :t] [:where [>= :v [rel/env :min-v]]] [:sort-limit 2 [:v :desc]]]]
        (is (= [2 3] (mapv :id (rel/q db2 q))))))))

;; ---------------------------------------------------------------------------
;; Query optimizer passes (relatum-9i3.5)

(deftest or-of-equalities-rewrites-to-contains-index-lookup
  (let [rows [{:id 1 :dept "eng" :sal 100}
              {:id 2 :dept "ops" :sal 200}
              {:id 3 :dept "hr"  :sal 150}
              {:id 4 :dept nil   :sal 50}]
        db (-> (rel/transact {} {:emp rows})
               (rel/mat [[:from :emp] [:hash :dept]]))]
    (testing "homogeneous :or of equalities plans as :lookup in explain"
      (let [q [[:from :emp] [:where [:or [= :dept "eng"] [= :dept "ops"]]]]
            ex (rel/explain db q)]
        (is (= :lookup (get-in ex [:where 0 :type])))
        (is (= [[:from :emp] [:hash :dept]] (get-in ex [:where 0 :index])))
        (is (= #{1 2} (set (map :id (rel/q db q)))))))

    (testing "nested :or, reversed args, mixed contains?, and nil value"
      (let [q1 [[:from :emp]
                [:where [:or [= "eng" :dept] [:or [= :dept "hr"] [= :dept nil]]]]]
            q2 [[:from :emp]
                [:where [:or [= :dept "eng"] [contains? #{"ops" "hr"} :dept]]]]
            q3 [[:from :emp]
                [:where [:or [= :dept "eng"] [= :dept "eng"]]]]]
        (is (= :lookup (get-in (rel/explain db q1) [:where 0 :type])))
        (is (= #{1 3 4} (set (map :id (rel/q db q1)))))
        (is (= :lookup (get-in (rel/explain db q2) [:where 0 :type])))
        (is (= #{1 2 3} (set (map :id (rel/q db q2)))))
        (is (= #{1} (set (map :id (rel/q db q3)))))))

    (testing "contains? / :or-of-equalities in non-first conjunct still uses index"
      (let [q [[:from :emp]
               [:where [> :sal 120] [:or [= :dept "eng"] [= :dept "ops"]]]]
            ex (rel/explain db q)]
        (is (= :lookup (get-in ex [:where 0 :type])))
        (is (= #{2} (set (map :id (rel/q db q)))))))

    (testing "non-homogeneous :or is not wrongly collapsed"
      (let [q [[:from :emp] [:where [:or [= :dept "eng"] [= :id 3]]]]]
        (is (= #{1 3} (set (map :id (rel/q db q)))))))))

(deftest constant-folding-and-boolean-simplification
  (let [db (rel/transact {} {:t [{:id 1 :k "a"} {:id 2 :k "b"}]})]
    (is (= #{1 2} (set (map :id (rel/q db [[:from :t] [:where true]])))))
    (is (= #{1} (set (map :id (rel/q db [[:from :t] [:where [= 1 1] [:and true [= :k "a"]]]])))))
    (is (= #{1} (set (map :id (rel/q db [[:from :t] [:where [:or false [= :k "a"]]]])))))
    (is (= #{1 2} (set (map :id (rel/q db [[:from :t] [:where [:not false]]])))))
    (is (nil? (rel/q db [[:from :t] [:where false]])))
    (is (nil? (rel/q db [[:from :t] [:where [= 1 2]]])))
    (is (nil? (rel/q db [[:from :t] [:where [:and [= :k "a"] false]]])))
    (testing "contradiction before ungrouped :agg preserves default row"
      (is (= [{:n 0}]
             (vec (rel/q db [[:from :t] [:where false] [:agg [] [:n count]]])))))))

(deftest redundant-sort-dropped-before-agg
  (let [db (rel/transact {} {:t [{:id 1 :g "a" :v 10}
                                 {:id 2 :g "b" :v 20}
                                 {:id 3 :g "a" :v 30}]})
        q1 [[:from :t] [:sort [:v :desc]] [:agg [] [:n count]]]
        q2 [[:from :t] [:sort [:v :asc]] [:agg [:g] [:s [rel/sum :v]]]]
        opt1 (dataflow/optimize-cold-query (dataflow/gg db) q1)]
    (is (= [[:from :t] [:agg [] [:n count]]] opt1))
    (is (= [{:n 3}] (vec (rel/q db q1))))
    (is (= #{{:g "a" :s 40} {:g "b" :s 20}} (set (rel/q db q2))))))

(deftest predicate-pushdown-and-safety-barriers
  (let [db (-> (rel/transact {} {:emp [{:id 1 :dept "eng" :sal 100 :name "alice"}
                                       {:id 2 :dept "ops" :sal 200 :name "bob"}
                                       {:id 3 :dept "eng" :sal 300 :name "carol"}]
                                 :dept [{:code "eng" :floor 1 :sal 999}
                                        {:code "ops" :floor 2 :sal 888}]})
               (rel/mat [[:from :emp] [:hash :dept]]))
        g (dataflow/gg db)]
    (testing "pushdown below :select (pass-through pushed, computed stays)"
      (let [q [[:from :emp]
               [:select :id :dept [:bonus [* :sal 2]]]
               [:where [= :dept "eng"] [> :bonus 300]]]
            opt (dataflow/optimize-cold-query g q)]
        (is (= [:where [= :dept "eng"]] (nth opt 1)))
        (is (= #{{:id 3 :dept "eng" :bonus 600}} (set (rel/q db q))))
        (is (= (set (rel/q (rel/mat db q) q)) (set (rel/q db q))))))

    (testing "pushdown below :extend (unwritten pushed, written/multi-key stays)"
      (let [q1 [[:from :emp]
                [:extend [:dbl [* :sal 2]]]
                [:where [= :dept "eng"] [> :dbl 250]]]
            opt1 (dataflow/optimize-cold-query g q1)
            q2 [[:from :emp]
                [:extend [[:dept :sal] [hash-map [:_ :dept] [:_ "hr"]]]]
                [:where [= :dept "hr"]]]]
        (is (= [:where [= :dept "eng"]] (nth opt1 1)))
        (is (= (set (rel/q (rel/mat db q1) q1)) (set (rel/q db q1))))
        (is (= (set (rel/q (rel/mat db q2) q2)) (set (rel/q db q2))))))

    (testing "pushdown below :without and :rename"
      (let [q1 [[:from :emp] [:without :name] [:where [= :dept "eng"]]]
            q2 [[:from :emp] [:rename {:name :full-name}] [:where [= :dept "eng"] [= :full-name "alice"]]]]
        (is (= [:where [= :dept "eng"]] (nth (dataflow/optimize-cold-query g q1) 1)))
        (is (= [:where [= :dept "eng"]] (nth (dataflow/optimize-cold-query g q2) 1)))
        (is (= (set (rel/q (rel/mat db q1) q1)) (set (rel/q db q1))))
        (is (= (set (rel/q (rel/mat db q2) q2)) (set (rel/q db q2))))))

    (testing "HAVING pushdown below grouped :agg"
      (let [q [[:from :emp]
               [:agg [:dept] [:total [rel/sum :sal]]]
               [:where [= :dept "eng"] [> :total 200]]]
            opt (dataflow/optimize-cold-query g q)]
        (is (= [:where [= :dept "eng"]] (nth opt 1)))
        (is (= #{{:dept "eng" :total 400}} (set (rel/q db q))))
        (is (= (set (rel/q (rel/mat db q) q)) (set (rel/q db q))))))

    (testing "inner join right-join-key equivalence pushdown pushes to BOTH sides"
      (let [q [[:from :emp]
               [:join [[:from :dept]] {:dept :code}]
               [:where [= :code "eng"]]]
            opt (dataflow/optimize-cold-query g q)]
        (is (= [:where [= :dept "eng"]] (nth opt 1)))
        (is (= [[:from :dept] [:where [= :code "eng"]]] (nth (nth opt 2) 1)))
        (is (= (set (rel/q (rel/mat db q) q)) (set (rel/q db q))))))

    (testing "schemaless collision safety: right :dept overwrites :sal, so [= :sal 999] must NOT push to :emp"
      (let [q [[:from :emp]
               [:join [[:from :dept]] {:dept :code}]
               [:where [= :sal 999]]]]
        (is (= (set (rel/q (rel/mat db q) q)) (set (rel/q db q))))
        (is (= #{1 3} (set (map :id (rel/q db q)))))))

    (testing "join with explicit right :select safely pushes disjoint left predicates"
      (let [q [[:from :emp]
               [:left-join [[:from :dept] [:select :code :floor]] {:dept :code}]
               [:where [= :dept "eng"] [= :floor 1]]]
            opt (dataflow/optimize-cold-query g q)]
        ;; :dept is not in right's :select #{:code :floor}, so it pushes to left;
        ;; :floor stays after :left-join because pushing into right would break left-join semantics!
        (is (= [:where [= :dept "eng"]] (nth opt 1)))
        (is (= (set (rel/q (rel/mat db q) q)) (set (rel/q db q))))))))

(deftest filter-reordering-and-exception-safety
  (let [db (-> (rel/transact {} {:t [{:id 1 :dept "eng" :active true :name "alice" :x 20}
                                     {:id 2 :dept "ops" :active false :name nil :x "not-a-num"}
                                     {:id 3 :dept "eng" :active true :name "bob" :x nil}]})
               (rel/mat [[:from :t] [:unique :id]]))]
    (testing "unique equality ordered before normal equality before boolean before regex"
      (let [pat #"a"
            q [[:from :t]
               [:where* [re-find pat :name] [= :active true] [= :dept "eng"] [= :id 1]]]
            opt (dataflow/optimize-cold-query (dataflow/gg db) q)
            preds (subvec (nth opt 1) 1)]
        (is (= [= :id 1] (nth preds 0)))
        (is (= [= :dept "eng"] (nth preds 1)))
        (is (= [= :active true] (nth preds 2)))
        (is (= [re-find pat :name] (nth preds 3)))
        (is (= #{1} (set (map :id (rel/q db q)))))))

    (testing "type and null guards stay ahead of non-total predicates (no spurious throws)"
      (is (= #{1} (set (map :id (rel/q db [[:from :t] [:where [number? :x] [> :x 10]]])))))
      (is (= #{1} (set (map :id (rel/q db [[:from :t] [:where [string? :name] [re-find #"ali" :name]]])))))
      (is (= #{1} (set (map :id (rel/q db [[:from :t] [:where [some? :x] [number? :x] [pos? :x]]]))))))))

(deftest hoisted-try-catch-preserves-relic-error-messages
  (let [db (rel/transact {} {:t [{:id 1 :a 10} {:id 2 :a nil}]})
        find-npe-ex (fn [t]
                      (loop [x t]
                        (when x
                          (if (and (ex-message x) (str/includes? (ex-message x) "consider using [:?"))
                            x
                            (recur (ex-cause x))))))]
    (doseq [[label q]
            [["cold :where" [[:from :t] [:where [> [+ :a 1] 5]]]]
             ["cold :extend" [[:from :t] [:extend [:b [+ :a 1]]]]]
             ["cold :select" [[:from :t] [:select [:b [+ :a 1]]]]]
             ["cold rel/sum" [[:from :t] [:agg [] [:s [rel/sum [+ :a 1]]]]]]]]
      (testing label
        (let [ex (try (doall (rel/q db q)) nil (catch Throwable t t))
              npe-ex (find-npe-ex ex)]
          (is (some? ex) (str label " should throw"))
          (is (some? npe-ex) (str label " cause chain should contain [:? hint, got: " (ex-message ex)))
          (is (= [+ :a 1] (:expr (ex-data npe-ex)))))))))

(deftest escaped-constants-in-or-rewrite-and-multi-index-fallback
  (let [db (-> (rel/transact {}
                             {:jobs [{:id 1 :status :active :v [1 2]}
                                     {:id 2 :status :done :v [3 4]}
                                     {:id 3 :status :paused :v [1 2]}]})
               (rel/mat [[:from :jobs] [:unique :id]])
               (rel/mat [[:from :jobs] [:hash :status]]))]
    (testing "duplicate escaped keyword in :or re-escapes constant"
      (let [q [[:from :jobs] [:where [:or [= :status [:_ :active]] [= :status [:_ :active]]]]]]
        (is (= #{1} (set (map :id (rel/q db q)))))
        (is (= #{1} (set (map :id (rel/q (rel/mat db q) q)))))))

    (testing "duplicate escaped vector in :or re-escapes constant"
      (let [q [[:from :jobs] [:where [:or [= :v [:_ [1 2]]] [= :v [:_ [1 2]]]]]]]
        (is (= #{1 3} (set (map :id (rel/q db q)))))
        (is (= #{1 3} (set (map :id (rel/q (rel/mat db q) q)))))))

    (testing "multi-index race fallback preserves escaped constants in residual post-filter"
      (let [q1 [[:from :jobs] [:where [= :id 1] [:or [= :status [:_ :active]] [= :status [:_ :done]]]]]
            q2 [[:from :jobs] [:where [= :id 3] [:or [= :status [:_ :active]] [= :status [:_ :done]]]]]]
        (is (= #{1} (set (map :id (rel/q db q1)))))
        (is (= #{1} (set (map :id (rel/q (rel/mat db q1) q1)))))
        (is (nil? (rel/q db q2)))
        (is (nil? (rel/q (rel/mat db q2) q2)))))))

(deftest join-pushdown-soundness-non-total-and-right-select-missing-key
  (testing "non-total predicate over inner join does not crash on nullable FK"
    (let [db (rel/transact {} {:orders [{:id 1 :cid 10} {:id 2 :cid nil}]
                               :custs [{:rid 10 :name "a"}]})
          q1 [[:from :orders]
              [:join [[:from :custs]] {:cid :rid}]
              [:where [> [+ :cid 1] 5]]]
          q2 [[:from :orders]
              [:join [[:from :custs]] {:cid :rid}]
              [:where [> [+ :rid 1] 5]]]]
      (is (= #{{:id 1 :cid 10 :rid 10 :name "a"}} (set (rel/q db q1))))
      (is (= (set (rel/q (rel/mat db q1) q1)) (set (rel/q db q1))))
      (is (= #{{:id 1 :cid 10 :rid 10 :name "a"}} (set (rel/q db q2))))
      (is (= (set (rel/q (rel/mat db q2) q2)) (set (rel/q db q2))))))

  (testing "non-total predicate over inner join with explicit right :select does not crash on non-joining row"
    (let [db (rel/transact {} {:l [{:id 1 :k 10 :x 10} {:id 2 :k 99 :x nil}]
                               :r [{:k 10 :b 1}]})
          q [[:from :l]
             [:join [[:from :r] [:select :k :b]] {:k :k}]
             [:where [> [+ :x 1] 5]]]]
      (is (= #{{:id 1 :k 10 :x 10 :b 1}} (set (rel/q db q))))
      (is (= (set (rel/q (rel/mat db q) q)) (set (rel/q db q))))))

  (testing "right-side :select omitting a key preserves left-side value via (conj l r)"
    (let [db (rel/transact {} {:l [{:id 1 :b 10}]
                               :r [{:id 1}]})
          q [[:from :l]
             [:join [[:from :r] [:select :id :b]] {:id :id}]
             [:where [= :b 10]]]]
      (is (= #{{:id 1 :b 10}} (set (rel/q db q))))
      (is (= #{{:id 1 :b 10}} (set (rel/q (rel/mat db q) q)))))))

(deftest sorted-set-not-reordered-before-type-guard
  (let [db (rel/transact {} {:t [{:id 1 :x 2} {:id 2 :x "str"} {:id 3 :x nil}]})
        q [[:from :t] [:where [number? :x] [contains? (sorted-set 1 2 3) :x]]]
        opt (dataflow/optimize-cold-query (dataflow/gg db) q)
        preds (subvec (nth opt 1) 1)]
    (is (= [number? :x] (nth preds 0)))
    (is (= #{{:id 1 :x 2}} (set (rel/q db q))))
    (is (= #{{:id 1 :x 2}} (set (rel/q (rel/mat db q) q))))))

(deftest plain-map-vector-table-deduplicates-in-direct-cold-q
  (let [db {:t [{:id 1 :k "a"} {:id 1 :k "a"} {:id 2 :k "b"}]}]
    (testing "1-step [:from :t] deduplicates plain vector table"
      (let [q [[:from :t]]]
        (is (= 2 (count (rel/q db q))))
        (is (= (set (rel/q (rel/mat db q) q)) (set (rel/q db q))))))

    (testing "filtered cold query deduplicates plain vector table"
      (let [q [[:from :t] [:where [= :k "a"]]]]
        (is (= 1 (count (rel/q db q))))
        (is (= (set (rel/q (rel/mat db q) q)) (set (rel/q db q))))))

    (testing "pipelined :sort-limit deduplicates plain vector table"
      (let [q [[:from :t] [:sort-limit 2 [:id :asc]]]]
        (is (= 2 (count (rel/q db q))))
        (is (= #{1 2} (set (map :id (rel/q db q)))))))))
