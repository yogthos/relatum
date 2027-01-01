(ns relatum.gaps-opt-test
  "Gap-closing invariants (net-change cancellation, materialized identity,
  deferred unique outcome validation) and the optimization tracks (column
  pruning, index-backed counts, explain/work reports, native kernels)."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [relatum.engine :as rel]
            [relatum.engine.dataflow :as dataflow]
            [relatum.engine.native :as native]))

(defn- result-set [db query]
  (let [node (dataflow/get-node (dataflow/gg db) query)]
    (cond
      (:result-set node) @(:result-set node)
      (:results node) (:results node)
      :else nil)))

(defn- group-calls-during [f]
  (let [calls (atom 0)
        orig dataflow/group]
    (with-redefs [dataflow/group (fn [& args]
                                   (swap! calls inc)
                                   (apply orig args))]
      {:value (f) :group-calls @calls})))

(defn- error-data [t]
  (loop [x t]
    (when x
      (let [d (ex-data x)]
        (if (or (contains? d :relatum.engine/error)
                (contains? d :relatum/error))
          d
          (recur (ex-cause x)))))))

(def ^:private base-db
  (rel/transact {}
                {:emp [{:id 1 :name "a" :salary 100 :dept "eng"}
                       {:id 2 :name "b" :salary 200 :dept "ops"}
                       {:id 3 :name "c" :salary 100 :dept "eng"}]
                 :dept [{:code "eng" :floor 1}
                        {:code "ops" :floor 2}]}))

(def ^:private q-view [[:from :emp] [:select :id]])
(def ^:private q-join [[:from :emp]
                       [:join [[:from :dept]] {:dept :code}]
                       [:select :id]])
(def ^:private q-join-full [[:from :emp]
                            [:join [[:from :dept]] {:dept :code}]])

;; ---------------------------------------------------------------------------
;; net-change cancellation and identity

(deftest no-op-update-returns-identical-db-and-empty-changes
  (testing "plain db"
    (is (identical? base-db
                    (rel/transact base-db [:update :emp (fn [r] r) [= :id 1]]))))
  (testing "watched db"
    (let [dbw (rel/watch base-db q-view)
          r (rel/track-transact dbw [:update :emp (fn [r] r) [= :id 1]])]
      (is (identical? dbw (:db r)))
      (is (= {:added [] :deleted []} (get (:changes r) q-view))))))

(deftest unread-column-update-stays-cancelled-and-keeps-result-identity
  (let [dbm (rel/mat base-db q-view)
        mrs1 (result-set dbm q-view)
        dbw (rel/watch base-db q-view)
        wrs1 (result-set dbw q-view)
        {:keys [db changes]} (rel/track-transact
                               dbw
                               [:update :emp (fn [row] (assoc row :salary 999))
                                [= :id 1]])
        dbm2 (rel/transact dbm
                           [:update :emp (fn [row] (assoc row :salary 999))
                            [= :id 1]])]
    (is (= {:added [] :deleted []} (get changes q-view)))
    (is (identical? wrs1 (result-set db q-view)))
    (is (identical? mrs1 (result-set dbm2 q-view)))
    (is (= #{{:id 1} {:id 2} {:id 3}} (set (rel/q dbm2 q-view))))))

(deftest read-column-update-reports-real-change
  (let [dbw (rel/watch base-db q-view)
        {:keys [changes]} (rel/track-transact dbw [:update :emp {:id 9} [= :id 1]])]
    (is (= [{:id 9}] (get-in changes [q-view :added])))
    (is (= [{:id 1}] (get-in changes [q-view :deleted])))))

(deftest insert-then-delete-in-one-transaction-is-net-zero
  (let [dbw (rel/watch base-db q-view)
        r (rel/track-transact dbw
                              [:insert :emp {:id 9 :name "z" :salary 1 :dept "eng"}]
                              [:delete-exact :emp
                               {:id 9 :name "z" :salary 1 :dept "eng"}])]
    (is (identical? dbw (:db r)))
    (is (= {:added [] :deleted []} (get (:changes r) q-view)))))

;; ---------------------------------------------------------------------------
;; deferred unique validation

(defn- swap-db []
  (rel/mat (rel/transact {} {:swap [{:id 1 :v 1} {:id 2 :v 2}]})
           [[:from :swap] [:unique :v]]))

(deftest unique-swaps-validate-against-transaction-outcome
  (let [db (swap-db)]
    (testing "two commands swap a unique value"
      (let [db2 (rel/transact db
                              [:update :swap {:v 2} [= :id 1]]
                              [:update :swap {:v 1} [= :id 2]])]
        (is (= #{{:id 1 :v 2} {:id 2 :v 1}}
               (set (rel/q db2 [[:from :swap]]))))))
    (testing "a temporary collision resolved later in the transaction is fine"
      (let [db2 (rel/transact db
                              [:update :swap {:v 2} [= :id 1]]
                              [:delete-exact :swap {:id 2 :v 2}])]
        (is (= #{{:id 1 :v 2}} (set (rel/q db2 [[:from :swap]]))))))
    (testing "a final collision raises the same unique error and leaves db alone"
      (let [d (try
                (rel/transact db [:update :swap {:v 2} [= :id 1]])
                nil
                (catch Throwable t (error-data t)))]
        (is (= :unique-key-violation (:relatum.engine/error d)))
        (is (= #{{:id 1 :v 1} {:id 2 :v 2}}
               (set (rel/q db [[:from :swap]]))))))
    (testing "two commands ending duplicate raise"
      (let [d (try
                (rel/transact db
                              [:update :swap {:v 3} [= :id 1]]
                              [:update :swap {:v 3} [= :id 2]])
                nil
                (catch Throwable t (error-data t)))]
        (is (= :unique-key-violation (:relatum.engine/error d)))))))

(deftest unique-lookup-sees-temporarily-collided-key
  (let [db (swap-db)
        seen (atom nil)
        db2 (rel/transact
              db
              [:update :swap {:v 2} [= :id 1]]
              (fn [transient-db]
                (reset! seen (set (rel/q transient-db
                                         [[:from :swap] [:where [= :v 2]]])))
                [:delete :swap [= :v 2] [= :id 2]]))]
    (is (= #{{:id 1 :v 2} {:id 2 :v 2}} @seen)
        "query-plan lookup through the unique index must see both collided rows")
    (is (= #{{:id 1 :v 2}} (set (rel/q db2 [[:from :swap]]))))))

;; ---------------------------------------------------------------------------
;; column pruning

(deftest materialized-join-and-select-prune-unread-columns
  (let [dbm (rel/mat base-db q-join)
        s1 (result-set dbm q-join)
        dbw (rel/watch base-db q-join)
        ws1 (result-set dbw q-join)
        {:keys [db changes]} (rel/track-transact
                               dbw
                               [:update :emp (fn [row] (assoc row :salary 777))
                                [= :id 1]])]
    (is (= {:added [] :deleted []} (get changes q-join)))
    (is (identical? ws1 (result-set db q-join)))
    (let [dbm2 (rel/transact dbm
                             [:update :emp (fn [row] (assoc row :salary 777))
                              [= :id 1]])]
      (is (identical? s1 (result-set dbm2 q-join)))
      (is (= #{{:id 1} {:id 2} {:id 3}} (set (rel/q dbm2 q-join)))))))

(deftest materialized-join-keeps-full-public-shape-and-prunes-work
  (let [dbm (rel/mat base-db q-join-full)
        dbm2 (rel/transact dbm
                           [:update :emp (fn [row] (assoc row :salary 150))
                            [= :id 1]])
        r1 (first (filter #(= 1 (:id %)) (rel/q dbm2 q-join-full)))]
    (is (= 150 (:salary r1)))
    (is (= "a" (:name r1)))
    (is (= "eng" (:dept r1)))
    (is (= "eng" (:code r1)))
    (is (= 1 (:floor r1))))
  (testing "unread update cancels before the join stage"
    (let [dbw (rel/watch base-db q-join)
          r (rel/track-transact dbw
                                {:work true}
                                [:update :emp (fn [row] (assoc row :salary 777))
                                 [= :id 1]])
          stages (get-in r [:work :stages])]
      (is (not (contains? stages :join)))
      (is (not (contains? stages :select))))))

(deftest materialized-extend-select-prunes-unread-columns
  (let [q [[:from :emp] [:extend [:x [* :salary 2]]] [:select :x]]
        dbm (rel/mat base-db q)
        s1 (result-set dbm q)
        dbm2 (rel/transact dbm
                           [:update :emp (fn [row] (assoc row :name "z"))
                            [= :id 1]])]
    (is (identical? s1 (result-set dbm2 q)))
    (is (= #{{:x 200} {:x 400}} (set (rel/q dbm2 q))))))

(deftest materialized-sort-limit-preserves-rows-before-limit
  (testing "duplicate rows on sort and selected columns survive to the limit"
    (let [db (rel/transact {} {:t [{:k 1 :v :a :junk 1}
                                   {:k 1 :v :a :junk 2}
                                   {:k 2 :v :b :junk 3}]})
          q [[:from :t] [:sort-limit 2 [:k]] [:select :v]]
          dbm (rel/mat db q)
          db2 (rel/transact db [:insert :t {:k 0 :v :z :junk 9}])
          dbm2 (rel/transact dbm [:insert :t {:k 0 :v :z :junk 9}])]
      (is (= #{{:v :a}} (set (rel/q db q))))
      (is (= #{{:v :a}} (set (rel/q dbm q))))
      (is (= (set (rel/q db2 q)) (set (rel/q dbm2 q))))
      (is (= #{{:v :z} {:v :a}} (set (rel/q dbm2 q))))))
  (testing "duplicate projected values before a limit"
    (let [db (rel/transact {} {:emp [{:id 1 :name "a"}
                                     {:id 1 :name "b"}
                                     {:id 2 :name "c"}]})
          q [[:from :emp] [:sort-limit 2 [:id]] [:select :id]]]
      (is (= #{{:id 1}} (set (rel/q (rel/mat db q) q)))))))

(defn- dep-ids [graph node-id]
  (loop [todo [node-id] seen #{}]
    (if-let [cur (peek todo)]
      (let [node (get graph cur)
            deps (keep (fn [dep] (dataflow/get-id graph dep)) (:deps node))]
        (recur (into (pop todo) deps) (conj seen cur)))
      seen)))

(deftest pruning-reuses-materialized-target-node
  (let [target [[:from :emp] [:select :id :name]]
        outer [[:from target] [:select :id]]
        db (-> base-db
               (rel/mat target)
               (rel/mat outer))
        graph (dataflow/gg db)
        target-id (dataflow/get-id graph target)
        outer-id (dataflow/get-id graph outer)]
    (is (integer? target-id))
    (is (integer? outer-id))
    (is (contains? (dep-ids graph outer-id) target-id)
        "pruning an outer query must depend on the existing materialized target node")
    (is (= #{{:id 1} {:id 2} {:id 3}} (set (rel/q db outer))))))

(deftest aggregate-input-not-collapsed-by-pruning
  (let [db (rel/transact {} {:T [{:id 1 :v 1 :w "x"}
                                 {:id 2 :v 1 :w "y"}
                                 {:id 3 :v 2 :w "z"}]})
        q [[:from :T] [:agg [] [:s [rel/sum :v]] [:n count]]]
        m (rel/mat db q)
        s1 (result-set m q)]
    (is (= [{:s 4 :n 3}] (rel/q db q)))
    (is (= [{:s 4 :n 3}] (rel/q m q)))
    (let [m-unread (rel/transact m [:update :T (fn [r] (assoc r :w "q")) [= :id 1]])]
      (is (identical? s1 (result-set m-unread q)))
      (is (= [{:s 4 :n 3}] (rel/q m-unread q))))
    (is (= [{:s 3 :n 3}]
           (rel/q (rel/transact m [:update :T (fn [r] (assoc r :v 1)) [= :id 3]]) q)))))

;; ---------------------------------------------------------------------------
;; index-backed counts

(deftest whole-table-count-uses-table-set-not-group
  (let [q [[:from :items] [:agg [] [:n count]]]
        db (rel/transact {} {:items [{:id 1 :cat "a"} {:id 2 :cat "a"} {:id 3 :cat "b"}]})]
    (is (= #{{:n 0}} (set (rel/q {} q))))
    (let [{:keys [value group-calls]}
          (group-calls-during
            (fn []
              (let [cold (set (rel/q db q))
                    m0 (rel/mat db q)
                    m1 (set (rel/q m0 q))
                    m2 (set (rel/q (rel/transact m0 [:insert :items {:id 4 :cat "c"}]) q))]
                {:cold cold :m1 m1 :m2 m2})))]
      (is (zero? group-calls))
      (is (= #{{:n 3}} (:cold value)))
      (is (= #{{:n 3}} (:m1 value)))
      (is (= #{{:n 4}} (:m2 value))))))

(deftest grouped-count-uses-hash-index-buckets-not-group
  (let [q [[:from :items] [:agg [:cat] [:n count]]]
        db (rel/mat (rel/transact {} {:items [{:id 1 :cat "a"}
                                              {:id 2 :cat "a"}
                                              {:id 3 :cat "b"}]})
                    [[:from :items] [:hash :cat]])]
    (let [{:keys [value group-calls]}
          (group-calls-during
            (fn []
              (let [cold (set (rel/q db q))
                    m0 (rel/mat db q)
                    m1 (set (rel/q m0 q))
                    m2 (set (rel/q (rel/transact m0
                                                 [:update :items {:cat "a"} [= :id 3]])
                                   q))]
                {:cold cold :m1 m1 :m2 m2})))]
      (is (zero? group-calls))
      (is (= #{{:cat "a" :n 2} {:cat "b" :n 1}} (:cold value)))
      (is (= #{{:cat "a" :n 2} {:cat "b" :n 1}} (:m1 value)))
      (is (= #{{:cat "a" :n 3}} (:m2 value))))))

(deftest equality-where-count-uses-lookup-bucket
  (let [q [[:from :items] [:where [= :cat "a"]] [:agg [] [:n count]]]
        db (rel/mat (rel/transact {} {:items [{:id 1 :cat "a"}
                                              {:id 2 :cat "b"}]})
                    [[:from :items] [:hash :cat]])]
    (let [{:keys [value group-calls]}
          (group-calls-during
            (fn []
              (let [cold (set (rel/q db q))
                    m0 (rel/mat db q)
                    m1 (set (rel/q m0 q))
                    m2 (set (rel/q (rel/transact m0 [:insert :items {:id 3 :cat "a"}]) q))]
                {:cold cold :m1 m1 :m2 m2})))]
      (is (zero? group-calls))
      (is (= #{{:n 1}} (:cold value)))
      (is (= #{{:n 1}} (:m1 value)))
      (is (= #{{:n 2}} (:m2 value))))))

(deftest count-with-expression-keeps-existing-path
  (let [db (rel/transact {} {:items [{:a 1} {:a 2} {:a nil}]})]
    (is (= [{:n 2}]
           (rel/q db [[:from :items] [:agg [] [:n [count :a]]]])))))

(deftest native-sum-kernel
  (is (= 10 (native/sum-longs (long-array [1 2 3 4]))))
  (is (= 0 (native/sum-sizes [])))
  (is (= 9 (native/sum-sizes [2 3 4]))))

;; ---------------------------------------------------------------------------
;; explain and work reports

(deftest explain-shows-scan-vs-index-per-where-clause
  (let [db (rel/mat base-db [[:from :emp] [:hash :dept]])
        qi [[:from :emp] [:where [= :dept "eng"]]]
        qs [[:from :emp] [:where [= :name "a"]]]
        ei (rel/explain db qi)
        es (rel/explain db qs)]
    (is (= :lookup (get-in ei [:where 0 :type])))
    (is (= [[:from :emp] [:hash :dept]] (get-in ei [:where 0 :index])))
    (is (= :scan (get-in es [:where 0 :type])))
    (is (= :lookup (get-in ei [:where 0 :predicates 0 :type])))
    (is (seq (get-in ei [:where 0 :alternatives])))
    (is (re-find #"lookup" (str/lower-case (rel/explain-str ei))))
    (is (false? (rel/materialized? db qi)) "explain is read-only")))

(deftest work-report-is-opt-in-and-does-not-change-results
  (let [dbw (rel/watch base-db q-view)
        tx [:update :emp (fn [row] (assoc row :salary 999)) [= :id 1]]
        plain (rel/track-transact dbw tx)
        with-work (rel/track-transact dbw {:work true} tx)
        explicit (rel/track-transact-with-work dbw tx)]
    (is (not (contains? plain :work)))
    (is (= (:changes plain) (:changes with-work)))
    (is (= (:changes plain) (:changes explicit)))
    (is (= (get-in with-work [:work :total])
           (get-in explicit [:work :total])))
    (is (map? (get-in with-work [:work :nodes])))
    (is (map? (get-in with-work [:work :stages])))))

(deftest work-report-aggregates-colliding-node-keys
  (let [work (volatile! {1 {:added 1 :deleted 0 :calls 1}
                         2 {:added 2 :deleted 1 :calls 3}})
        graph {1 {:relvar [[:from :emp]]}
               2 {:relvar [[:from :emp]]}}
        report (@#'dataflow/work-report work graph)]
    (is (= {:added 3 :deleted 1 :calls 4}
           (get-in report [:nodes [[:from :emp]]])))
    (is (= {:added 3 :deleted 1 :calls 4} (:total report)))))
