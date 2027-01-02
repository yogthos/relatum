(ns relatum.gaps-opt-test
  "Gap-closing invariants (net-change cancellation, materialized identity,
  deferred unique outcome validation) and the optimization tracks (column
  pruning, index-backed counts, cold batch aggregates, explain/work reports,
  and EvaCol-style differential branching invariants)."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [relatum.core :as rc]
            [relatum.engine :as rel]
            [relatum.engine.dataflow :as dataflow]))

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

(deftest composite-index-where-count-checks-prefix-and-residual-filters
  (let [db (-> (rel/transact {} {:items [{:id 1 :dept "eng" :cat "a" :salary 100}
                                         {:id 2 :dept "ops" :cat "a" :salary 200}
                                         {:id 3 :dept "eng" :cat "b" :salary 300}]})
               (rel/mat [[:from :items] [:hash :dept :cat]]))]
    (testing "non-leading column does not mis-index into the leading level"
      (let [q [[:from :items] [:where [= :cat "a"]] [:agg [] [:n count]]]]
        (is (= #{{:n 2}} (set (rel/q db q))))
        (is (= #{{:n 2}} (set (rel/q (rel/mat db q) q))))
        (is (nil? (:count-shortcut (rel/explain db q))))))
    (testing "leading column prefix uses the index bucket"
      (let [q [[:from :items] [:where [= :dept "eng"]] [:agg [] [:n count]]]
            {:keys [value group-calls]}
            (group-calls-during
              #(let [m (rel/mat db q)]
                 [(set (rel/q db q))
                  (set (rel/q m q))
                  (set (rel/q (rel/transact m [:insert :items {:id 4 :dept "eng" :cat "c" :salary 50}]) q))]))]
        (is (zero? group-calls))
        (is (= [#{{:n 2}} #{{:n 2}} #{{:n 3}}] value))
        (is (= :where (get-in (rel/explain db q) [:count-shortcut :kind])))))
    (testing "multi-column composite prefix uses the index bucket"
      (let [q [[:from :items] [:where [= :dept "eng"] [= :cat "a"]] [:agg [] [:n count]]]
            {:keys [value group-calls]}
            (group-calls-during
              #(let [m (rel/mat db q)]
                 [(set (rel/q db q))
                  (set (rel/q m q))
                  (set (rel/q (rel/transact m [:insert :items {:id 4 :dept "eng" :cat "a" :salary 50}]) q))]))]
        (is (zero? group-calls))
        (is (= [#{{:n 1}} #{{:n 1}} #{{:n 2}}] value))))
    (testing "residual non-indexed filter falls back safely"
      (let [q [[:from :items] [:where [= :dept "eng"] [> :salary 150]] [:agg [] [:n count]]]]
        (is (= #{{:n 1}} (set (rel/q db q))))
        (is (= #{{:n 1}} (set (rel/q (rel/mat db q) q))))
        (is (nil? (:count-shortcut (rel/explain db q))))))))

(deftest extend-and-select-multi-key-bindings-preserve-fallback-columns
  (let [db (rel/transact {} {:t [{:id 1 :a 10 :b 20 :c 30}]})]
    (testing ":extend multi-key binding retains omitted fallback key"
      (let [q [[:from :t] [:extend [[:a :b] [hash-map [:_ :a] :c]]] [:select :a :b]]]
        (is (= #{{:a 30 :b 20}} (set (rel/q db q))))
        (is (= #{{:a 30 :b 20}} (set (rel/q (rel/mat db q) q))))))
    (testing ":select multi-key binding retains omitted fallback key"
      (let [q [[:from :t] [:select [[:a :b] [hash-map [:_ :a] :c]]]]]
        (is (= #{{:a 30 :b 20}} (set (rel/q db q))))
        (is (= #{{:a 30 :b 20}} (set (rel/q (rel/mat db q) q))))))))

(deftest plain-select-does-not-stack-redundant-retain-node
  (let [db (rel/mat base-db q-view)
        relvars (set (keys (::dataflow/ids (dataflow/gg db))))]
    (is (not-any? #(and (vector? %) (some (fn [s] (and (vector? s) (= :retain (first s)))) %))
                  relvars)
        "plain keyword :select already cancels unread columns at its own transform")))

(deftest composite-unique-collision-unwraps-trailing-columns-in-plan-lookup
  (let [db (-> (rel/transact {} {:t [{:id 1 :a 1 :b 2} {:id 2 :a 1 :b 3}]})
               (rel/mat [[:from :t] [:unique :a :b]]))
        seen (atom nil)
        db2 (rel/transact
              db
              [:update :t {:b 3} [= :id 1]]
              (fn [tdb]
                (reset! seen (set (rel/q tdb [[:from :t] [:where [= :a 1]]])))
                [:delete :t [= :id 2]]))]
    (is (= #{{:id 1 :a 1 :b 3} {:id 2 :a 1 :b 3}} @seen))
    (is (= #{{:id 1 :a 1 :b 3}} (set (rel/q db2 [[:from :t]]))))))

(deftest sort-limit-sharing-and-view-identity
  (let [db (rel/transact {} {:t [{:k 1 :v :a} {:k 2 :v :b} {:k 3 :v :c}]})
        q-lim [[:from :t] [:sort-limit 2 [:k]]]
        q1 [[:from :t] [:sort-limit 2 [:k]] [:select :v]]
        q2 [[:from :t] [:sort-limit 2 [:k]] [:select :k]]]
    (testing "second query sharing a materialized sort-limit node initializes populated"
      (let [db2 (-> db (rel/mat q1) (rel/mat q2))]
        (is (= #{{:v :a} {:v :b}} (set (rel/q db2 q1))))
        (is (= #{{:k 1} {:k 2}} (set (rel/q db2 q2))))))
    (testing "insert beyond limit preserves :view identity"
      (let [db1 (rel/mat db q-lim)
            v1 (:view (dataflow/get-node (dataflow/gg db1) q-lim))
            db2 (rel/transact db1 [:insert :t {:k 99 :v :z}])
            v2 (:view (dataflow/get-node (dataflow/gg db2) q-lim))]
        (is (identical? v1 v2))
        (is (= [{:k 1 :v :a} {:k 2 :v :b}] v2))))))

(deftest empty-watched-view-is-initialized-and-keeps-identity
  (let [q [[:from :emp] [:where [> :salary 9999]]]
        dbw (rel/watch base-db q)
        node (dataflow/get-node (dataflow/gg dbw) q)
        rs1 (result-set dbw q)]
    (is (contains? node :results))
    (is (nil? (rel/q dbw q)))
    (let [{:keys [db changes]} (rel/track-transact dbw [:insert :emp {:id 9 :name "z" :salary 10 :dept "ops"}])]
      (is (= {:added [] :deleted []} (get changes q)))
      (is (identical? rs1 (result-set db q))))))

(deftest rel-any-works-across-agg-index-tree-splits
  (let [rows (mapv (fn [i] {:id i :flag (= i 0)}) (range 80))
        db (rel/transact {} {:t rows})
        q [[:from :t] [:agg [] [:has [rel/any :flag]] [:none [rel/not-any :flag]]]]
        dbm (rel/mat db q)]
    (is (= [{:has true :none false}] (rel/q db q)))
    (is (= [{:has true :none false}] (rel/q dbm q)))
    (let [dbm2 (rel/transact dbm [:delete-exact :t {:id 0 :flag true}])]
      (is (= [{:has false :none true}] (rel/q dbm2 q)))
      (is (= [{:has false :none true}] (rel/q (rel/strip-meta dbm2) q))))))

(deftest cold-batch-agg-handles-union-and-multi-agg
  (let [db (rel/transact {} {:a [{:id 1 :g "x" :v 10} {:id 2 :g "y" :v 20}]
                             :b [{:id 2 :g "y" :v 20} {:id 3 :g "x" :v 30}]})
        q1 [[:union :a :b] [:agg [] [:s [rel/sum :v]] [:mx [max :v]]]]
        q2 [[:union :a :b] [:agg [:g] [:s [rel/sum :v]] [:mn [min :v]]]]]
    (is (= #{{:s 60 :mx 30}} (set (rel/q db q1))))
    (is (= (set (rel/q db q1)) (set (rel/q (rel/mat db q1) q1))))
    (is (= #{{:g "x" :s 40 :mn 10} {:g "y" :s 20 :mn 20}} (set (rel/q db q2))))
    (is (= (set (rel/q db q2)) (set (rel/q (rel/mat db q2) q2))))))

;; ---------------------------------------------------------------------------
;; explain and work reports

(deftest explain-shows-scan-vs-index-per-where-clause
  (let [db (rel/mat base-db [[:from :emp] [:hash :dept]])
        qi [[:from :emp] [:where [= :dept "eng"]]]
        qs [[:from :emp] [:where [= :name "a"]]]
        qw* [[:from :emp] [:where* [= :dept "eng"]]]
        qres [[:from :emp] [:where [= :dept "eng"] [> :salary 50]]]
        qc [[:from :emp] [:agg [:dept] [:n count]]]
        ei (rel/explain db qi)
        es (rel/explain db qs)
        ew* (rel/explain db qw*)
        eres (rel/explain db qres)
        ec (rel/explain db qc)]
    (is (= :lookup (get-in ei [:where 0 :type])))
    (is (= [[:from :emp] [:hash :dept]] (get-in ei [:where 0 :index])))
    (is (= :scan (get-in es [:where 0 :type])))
    (is (= :scan (get-in ew* [:where 0 :type])) ":where* bypasses index planning")
    (is (= [[> :salary 50]] (get-in eres [:where 0 :residual-exprs])))
    (is (= :group (get-in ec [:count-shortcut :kind])))
    (is (false? (:materialized ei)))
    (is (true? (:materialized (rel/explain (rel/mat db qi) qi))))
    (is (= :lookup (get-in ei [:where 0 :predicates 0 :type])))
    (is (seq (get-in ei [:where 0 :alternatives])))
    (is (re-find #"lookup" (str/lower-case (rel/explain-str ei))))
    (is (re-find #"shortcut" (str/lower-case (rel/explain-str ec))))
    (is (false? (rel/materialized? db qi)) "explain is read-only")
    (is (= ei (rc/explain db qi)))
    (is (= (rel/explain-str ei) (rc/explain-str db qi)))))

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
    (is (map? (get-in with-work [:work :stages]))))
  (testing "work report handles eduction-producing operators (:where, :agg, :join)"
    (let [qw [[:from :emp] [:where [> :salary 50]]]
          qa [[:from :emp] [:agg [] [:s [rel/sum :salary]]]]
          dbw (-> base-db (rel/watch qw) (rel/watch qa) (rel/watch q-join))
          r (rel/track-transact dbw {:work true} [:update :emp {:dept "ops"} [= :id 1]])]
      (is (pos? (get-in r [:work :total :calls])))
      (is (contains? (get-in r [:work :stages]) :join))
      (is (= {:added [] :deleted []} (get-in r [:changes q-join])))))
  (testing "table named :work in map-form track-transact is not mistaken for opts"
    (let [dbw (rel/watch {} :work)
          r (rel/track-transact dbw {:work [{:id 1 :title "task"}]})]
      (is (= #{{:id 1 :title "task"}} (set (rel/q (:db r) [[:from :work]]))))
      (is (= [{:id 1 :title "task"}] (get-in r [:changes :work :added]))))))

(deftest work-report-aggregates-colliding-node-keys
  (let [work (volatile! {1 {:added 1 :deleted 0 :calls 1}
                         2 {:added 2 :deleted 1 :calls 3}})
        graph {1 {:relvar [[:from :emp]]}
               2 {:relvar [[:from :emp]]}}
        report (@#'dataflow/work-report work graph)]
    (is (= {:added 3 :deleted 1 :calls 4}
           (get-in report [:nodes [[:from :emp]]])))
    (is (= {:added 3 :deleted 1 :calls 4} (:total report)))))

;; ---------------------------------------------------------------------------
;; EvaCol-style differential branching invariant test

(deftest differential-branching-views-invariants
  (let [rng (let [s (volatile! 20270101)]
              (fn [n]
                (vswap! s #(mod (* 48271 %) 2147483647))
                (mod (quot @s 7) n)))
        depts ["eng" "ops" "sales"]
        queries
        {:sel       [[:from :emp] [:select :id :dept]]
         :where-sel [[:from :emp] [:where [>= :salary 150]] [:select :id :name]]
         :join-sel  [[:from :emp] [:join [[:from :dept]] {:dept :code}] [:select :id :floor]]
         :ljoin     [[:from :emp] [:left-join [[:from :dept]] {:dept :code}] [:select :id :floor]]
         :ext-sel   [[:from :emp] [:extend [:dbl [* :salary 2]]] [:select :id :dbl]]
         :cnt-all   [[:from :emp] [:agg [] [:n count]]]
         :cnt-dept  [[:from :emp] [:agg [:dept] [:n count]]]
         :cnt-eng   [[:from :emp] [:where [= :dept "eng"]] [:agg [] [:n count]]]
         :sum-dept  [[:from :emp] [:agg [:dept] [:s [rel/sum :salary]] [:n count]]]
         :any-high  [[:from :emp] [:agg [] [:hi [rel/any [>= :salary 200]]]]]
         :top2      [[:from :emp] [:sort-limit 2 [:salary :desc] [:id :asc]] [:select :id]]}
        init-db (-> (rel/transact {}
                                  {:emp (mapv (fn [i]
                                                {:id i :name (str "u" i)
                                                 :salary (* 50 (inc (mod i 5)))
                                                 :dept (nth depts (mod i 3))
                                                 :note "init"})
                                              (range 1 16))
                                   :dept [{:code "eng" :floor 1}
                                          {:code "ops" :floor 2}]})
                    (rel/mat [[:from :emp] [:unique :id]])
                    (rel/mat [[:from :emp] [:hash :dept]]))
        init-db (reduce (fn [d q] (rel/watch (rel/mat d q) q)) init-db (vals queries))
        check-step
        (fn [before after changes label]
          (let [plain (rel/strip-meta after)]
            (doseq [[k q] queries]
              (let [was (set (rel/q before q))
                    now (set (rel/q after q))
                    fresh (set (rel/q plain q))
                    ch (get changes q)
                    exp-add (set/difference now was)
                    exp-del (set/difference was now)]
                (is (= fresh now) (str label " " k " differs from fresh"))
                (is (= exp-add (set (:added ch))) (str label " " k " :added wrong"))
                (is (= exp-del (set (:deleted ch))) (str label " " k " :deleted wrong"))
                (when (= was now)
                  (is (identical? (result-set before q) (result-set after q))
                      (str label " " k " equal result lost identity")))))))]
    (loop [step 0 db init-db snapshots [{:db init-db :snap (into {} (map (fn [[k q]] [k (set (rel/q init-db q))]) queries))}]]
      (if (= step 40)
        ;; Every historical snapshot kept along the way must still match its original answers
        (doseq [{old-db :db snap :snap} snapshots
                [k q] queries]
          (is (= (get snap k) (set (rel/q old-db q))) (str "historical snapshot drifted for " k)))
        (let [id (inc (rng 15))
              kind (rng 8)
              tx (case kind
                   ;; unread column update (should cancel everywhere)
                   0 [[:update :emp (fn [r] (assoc r :note (str "n" step))) [= :id id]]]
                   ;; no-op update
                   1 [[:update :emp identity [= :id id]]]
                   ;; salary change
                   2 [[:update :emp {:salary (* 50 (inc (rng 6)))} [= :id id]]]
                   ;; dept change
                   3 [[:update :emp {:dept (nth depts (rng 3))} [= :id id]]]
                   ;; insert + delete cancel in one tx
                   4 [[:insert :emp {:id 999 :name "tmp" :salary 300 :dept "eng" :note "x"}]
                      [:delete-exact :emp {:id 999 :name "tmp" :salary 300 :dept "eng" :note "x"}]]
                   ;; multi-command swap of unique ids
                   5 (let [id2 (inc (mod id 15))]
                       (if (= id id2)
                         [[:update :emp identity [= :id id]]]
                         [[:update :emp {:id 1000} [= :id id]]
                          [:update :emp {:id id} [= :id id2]]
                          [:update :emp {:id id2} [= :id 1000]]]))
                   ;; dept floor change (touches join right-hand side)
                   6 [[:update :dept {:floor (inc (rng 9))} [= :code (nth ["eng" "ops"] (rng 2))]]]
                   ;; insert or delete a transient row
                   7 (let [tid (+ 100 (rng 4))]
                       (if (seq (rel/q db [[:from :emp] [:where [= :id tid]]]))
                         [[:delete :emp [= :id tid]]]
                         [[:insert :emp {:id tid :name (str "t" tid) :salary (* 50 (inc (rng 6)))
                                         :dept (nth depts (rng 3)) :note "t"}]])))
              res (apply rel/track-transact db {:work true} tx)
              after (:db res)]
          (check-step db after (:changes res) (str "step-" step "-kind-" kind))
          ;; Branch off an earlier snapshot periodically
          (let [snapshots (if (zero? (mod step 5))
                            (conj snapshots {:db after :snap (into {} (map (fn [[k q]] [k (set (rel/q after q))]) queries))})
                            snapshots)
                next-db (if (and (pos? step) (zero? (mod step 11)))
                          (:db (nth snapshots (rng (count snapshots))))
                          after)]
            (recur (inc step) next-db snapshots)))))))

(deftest btree-equality-counts-lookups-incomparable-and-or-dedup
  (let [rows [{:id 1 :x 1 :y 10}
              {:id 2 :x 1.0 :y 10}
              {:id 3 :x 2 :y 20}]
        db (-> (rel/transact {} {:nums rows})
               (rel/mat [[:from :nums] [:btree :x]]))
        db-comp (-> (rel/transact {} {:nums rows})
                    (rel/mat [[:from :nums] [:btree :x :y]]))]
    (testing "count shortcuts are excluded for :btree (:where and :group)"
      (let [q-where [[:from :nums] [:where [= :x 1]] [:agg [] [:n count]]]
            q-group [[:from :nums] [:agg [:x] [:n count]]]]
        (is (nil? (:count-shortcut (rel/explain db q-where))))
        (is (nil? (:count-shortcut (rel/explain db q-group))))
        (is (= [{:n 1}] (vec (rel/q db q-where))))
        (is (= #{{:x 1 :n 1} {:x 1.0 :n 1} {:x 2 :n 1}} (set (rel/q db q-group))))
        (let [dbm (-> db (rel/mat q-where) (rel/mat q-group))]
          (is (= [{:n 1}] (vec (rel/q dbm q-where))))
          (is (= #{{:x 1 :n 1} {:x 1.0 :n 1} {:x 2 :n 1}} (set (rel/q dbm q-group))))
          (let [dbm2 (rel/transact dbm [:insert :nums {:id 4 :x 1.0 :y 10}])]
            (is (= [{:n 1}] (vec (rel/q dbm2 q-where))))
            (is (= #{{:x 1 :n 1} {:x 1.0 :n 2} {:x 2 :n 1}} (set (rel/q dbm2 q-group))))
            (let [dbm3 (rel/transact dbm2 [:insert :nums {:id 5 :x 1 :y 10}])]
              (is (= [{:n 2}] (vec (rel/q dbm3 q-where))))
              (is (= #{{:x 1 :n 2} {:x 1.0 :n 2} {:x 2 :n 1}} (set (rel/q dbm3 q-group)))))))))

    (testing "direct cold :btree equality, incomparable keys, and :or dedup"
      (is (= #{{:id 1 :x 1 :y 10}} (set (rel/q db [[:from :nums] [:where [= :x 1]]]))))
      (is (= #{{:id 2 :x 1.0 :y 10}} (set (rel/q db [[:from :nums] [:where [= :x 1.0]]]))))
      (is (nil? (rel/q db [[:from :nums] [:where [= :x "str"]]])))
      (let [or-res (rel/q db [[:from :nums] [:where [:or [= :x 1] [= :x 1.0]]]])]
        (is (= 2 (count or-res)))
        (is (= #{{:id 1 :x 1 :y 10} {:id 2 :x 1.0 :y 10}} (set or-res))))
      (is (= #{{:id 1 :x 1 :y 10}}
             (set (rel/q db [[:from :nums] [:where [:or [= :x "str"] [= :x 1]]]])))))

    (testing "multi-clause compile-plan path on :btree (single and composite)"
      (is (= #{{:id 1 :x 1 :y 10}} (set (rel/q db [[:from :nums] [:where [= :x 1] [> :id 0]]]))))
      (is (nil? (rel/q db [[:from :nums] [:where [= :x "str"] [> :id 0]]])))
      (let [or-res (rel/q db [[:from :nums] [:where [:or [= :x 1] [= :x 1.0]] [> :id 0]]])]
        (is (= 2 (count or-res)))
        (is (= #{{:id 1 :x 1 :y 10} {:id 2 :x 1.0 :y 10}} (set or-res))))
      (is (= #{{:id 1 :x 1 :y 10}} (set (rel/q db-comp [[:from :nums] [:where [= :x 1] [= :y 10]]]))))
      (is (nil? (rel/q db-comp [[:from :nums] [:where [= :x "str"] [= :y 10]]]))))))

(deftest explain-aligns-with-optimize-cold-query
  (let [db (rel/mat base-db [[:from :emp] [:hash :dept]])
        q [[:from :emp] [:select :id :dept] [:where [= :dept "eng"]]]
        ex (rel/explain db q)]
    (is (= q (:query ex)))
    (is (false? (:materialized ex)))
    (is (= :lookup (get-in ex [:where 0 :type])))
    (is (= [[:from :emp] [:hash :dept]] (get-in ex [:where 0 :index])))
    (is (false? (rel/materialized? db q)) "explain remains read-only")
    (let [ex-mat (rel/explain (rel/mat db q) q)]
      (is (= q (:query ex-mat)))
      (is (true? (:materialized ex-mat))))))
