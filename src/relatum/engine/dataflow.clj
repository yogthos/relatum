(ns ^:no-doc relatum.engine.dataflow
  "Core dataflow implementation - the 'innards'. All functions in this namespace
  should be considered private."
  (:require [relatum.engine.agg-index :as gai]
            [relatum.engine.util :as u]
            [relatum.engine.expr :as e]
            [relatum.engine.relvar :as r]
            [relatum.engine.db :as w]
            [clojure.set :as set]
            [clojure.string :as str]))

(defn where-pred [exprs]
  (case (count exprs)
    0 (constantly true)
    1 (e/row-fn (first exprs))
    (apply every-pred (map e/row-fn exprs))))

(defn without-fn [cols]
  #(apply dissoc % cols))

(defn- overwrite-keys
  [m1 m2 ks]
  (if (nil? m2)
    m1
    (reduce (fn [m k] (let [v (m2 k ::not-found)]
                         (if (identical? ::not-found v)
                          m
                          (assoc m k v)))) m1 ks)))

(defn bind-fn [binding]
  (if (keyword? binding)
    (case binding
      (:relatum.engine/* :*) conj
      #(assoc %1 binding %2))
    #(overwrite-keys %1 %2 binding)))

(defn extend-form-fn [form]
  (cond
    (vector? form)
    (let [[binding expr] form
          expr-fn (e/row-fn expr)
          bind (bind-fn binding)]
      (fn bind-extend [row] (bind row (expr-fn row))))

    :else (throw (ex-info "Not a valid binding form, expected a vector [binding expr]" {}))))

(defn extend-form-cols [form]
  (let [[binding] form]
    (if (keyword? binding)
      (case binding
        (:* :relatum.engine/*) (u/raise "Cannot use ::rel/* in select expressions yet, use :extend.")
        [binding])
      (vec binding))))

(defn extend-fn [extensions]
  (case (count extensions)
    0 identity
    1 (extend-form-fn (first extensions))
    (apply comp (rseq (mapv extend-form-fn extensions)))))

(defn- expand-form-fn [form]
  (let [[binding expr] form
        expr-fn (e/row-fn expr)
        bind-fn (bind-fn binding)]
    (fn [row]
      (for [v (expr-fn row)]
        (bind-fn row v)))))

(defn expand-fn [expansions]
  (case (count expansions)
    0 (constantly #{})
    1 (expand-form-fn (first expansions))
    (let [exp-xforms (mapv (comp mapcat expand-form-fn) expansions)
          exp-xf (apply comp (rseq exp-xforms))]
      #(into #{} exp-xf [%]))))

(defn req-col-check [relvar col]
  (let [table-key-or-name (if-some [tk (r/unwrap-table-key relvar)] tk "(derived relvar)")]
    {:pred [some? col],
     :error [str [:relatum.engine/esc col] " required by " [:relatum.engine/esc table-key-or-name] ", but not found."]}))

(def ^:dynamic *check-violations* nil)

(defn- bad-check [relvar check row]
  (if-some [m *check-violations*]
    (do
      (set! *check-violations* (update m [relvar check] u/set-conj row))
      row)
    (let [{:keys [error]} check
          error-fn (e/row-fn (or error "Check constraint violation"))]
      (u/raise (error-fn row) {:relatum.engine/error :check-violation
                               :check check,
                               :row row,
                               :relvar relvar}))))

(defn- good-check [relvar check row]
  row)

(defn- check-pred [relvar check]
  (if (map? check)
    (let [{:keys [pred]} check
          pred-fn (e/row-fn pred)]
      (fn [m]
        (let [r (pred-fn m)]
          (if r
            (good-check relvar check m)
            (bad-check relvar check m)))))
    (let [f2 (e/row-fn check)]
      (fn [m]
        (let [r (f2 m)]
          (if r
            (good-check relvar check m)
            (bad-check relvar check m)))))))

(defn check-fn [relvar checks]
  (case (count checks)
    0 identity
    1 (check-pred relvar (first checks))
    (apply comp (rseq (mapv #(check-pred relvar %) checks)))))

(def ^:dynamic *ids* nil)
(def ^:dynamic *idn* nil)

(defn get-id [graph relvar]
  ((::ids graph {}) relvar))

(defn get-node [graph relvar]
  (graph (get-id graph relvar)))

(defn id [relvar]
  (or (get *ids* relvar)
      (if-not *idn*
        (u/raise "*idn* not bound adding to graph")
        (let [n *idn*]
          (set! *ids* (assoc *ids* relvar n))
          (set! *idn* (inc n))
          n))))

(defn mem
  [relvar]
  (if-some [table-key (r/unwrap-table-key relvar)]
    [(fn mget
       ([db]
        (db table-key))
       ([db default]
        (db table-key default)))
     (fn mset [& _] (u/raise "Cannot call mset on table memory"))]
    (let [id (id relvar)]
      [(fn mget
         ([db] (:mem (db id)))
         ([db default] (:mem (db id) default)))
       (fn mset
         [db val]
         (assoc db id (assoc (db id) :mem val)))])))

(defn- flow [relvar f & more]
  (loop [ret (array-map (id relvar) f)
         more more]
    (if-some [[relvar f & tail] (seq more)]
      (recur (assoc ret (id relvar) f) tail)
      ret)))

(defn- delta-empty? [coll]
  (or (nil? coll)
      (if (counted? coll)
        (zero? (count coll))
        (empty? coll))))

(defn- realize-delta [coll]
  (cond
    (nil? coll) nil
    (or (vector? coll) (set? coll) (map? coll)) coll
    :else (vec coll)))

(defn- normalize-delta
  "Cancels rows present in both the inserted and deleted deltas. Returns
  [net-inserted net-deleted], with nil for an empty side. Non-nil sides are
  realized counted collections."
  [inserted deleted]
  (let [ins (realize-delta inserted)
        dels (realize-delta deleted)]
    (cond
      (and (delta-empty? ins) (delta-empty? dels)) [nil nil]

      (delta-empty? dels)
      [ins nil]

      (delta-empty? ins)
      [nil dels]

      (and (= 1 (count ins)) (= 1 (count dels)))
      (if (= (first ins) (first dels))
        [nil nil]
        [ins dels])

      :else
      (let [ins-set (if (set? ins) ins (set ins))
            del-set (if (set? dels) dels (set dels))
            ni (into [] (comp (remove del-set) (distinct)) ins)
            nd (into [] (comp (remove ins-set) (distinct)) dels)]
        [(when (seq ni) ni)
         (when (seq nd) nd)]))))

(defn- normalize-forward [f]
  (fn normalized-forward [db inserted deleted]
    (let [[inserted deleted] (normalize-delta inserted deleted)]
      (if (and (nil? inserted) (nil? deleted))
        db
        (f db inserted deleted)))))

(def ^:dynamic *no-mat*
  "Bound by query for dataflow nodes that only being materialized for query, not to keep."
  nil)

(defn- same-size? [coll1 coll2] (= (count coll1) (count coll2)))

(defn transform
  "Returns a transform node, applying (f) to each row. As (f) may narrow rows such that n input rows
  = 1 output row, a deduping index is used that keeps track of all inputs, a row is only deletable if all
  possible inputs that can produce the output have been deleted.

  It is important therefore to use transform also on any narrowing, such as join, expand and so on."
  [graph self left f]
  (let [[mget mset] (mem self)]
    {:deps [left]
     :flow (flow left (fn [db inserted deleted forward]
                        (let [idx (mget db {})
                              adds (u/mutable-list)
                              dels (u/mutable-list)
                              nidx (reduce (fn [idx row]
                                             (let [new-row (f row)
                                                   s (idx new-row #{})
                                                   ns (disj s row)]
                                               (cond
                                                 (same-size? s ns) idx
                                                 (empty? ns) (do (u/add-to-mutable-list dels new-row)
                                                                 (dissoc idx new-row))
                                                 :else (assoc idx new-row ns)))) idx deleted)

                              nidx (reduce (fn [idx row]
                                             (let [new-row (f row)
                                                   s (idx new-row #{})
                                                   ns (conj s row)]
                                               (if (same-size? s ns)
                                                 idx
                                                 (let [nidx (assoc idx new-row ns)]
                                                   (when-not (same-size? nidx idx)
                                                     (u/add-to-mutable-list adds new-row))
                                                   nidx)))) nidx inserted)
                              db (mset db nidx)
                              adds (u/iterable-mut-list adds)
                              dels (u/iterable-mut-list dels)]
                          (forward db adds dels))))
     :provide (fn [db] (some-> (mget db) not-empty keys))}))

(defn transform-unsafe
  "Like transform but with no narrowing protection, faster but only use if you guarantee that inputs rows do not converge
  on the same output rows, otherwise you'll get glitches."
  [graph self left f]
  (let [xf (map f)]
    {:deps [left]
     :flow (flow left (fn [db inserted deleted forward] (forward db (eduction xf inserted) (eduction xf deleted))))}))

(defn union
  "Set union, rows in either left or right are flowed."
  [graph self left right]
  (let [[mgetl] (mem left)
        [mgetr] (mem right)]
    {:deps (if (seq left) [left right] [right])
     :flow (flow left (fn [db inserted deleted forward]
                        (let [ridx (mgetr db #{})
                              deleted (eduction (remove ridx) deleted)]
                          (forward db inserted deleted)))
                 right (fn [db inserted deleted forward]
                         (let [lidx (mgetl db #{})
                               deleted (eduction (remove lidx) deleted)]
                           (forward db inserted deleted))))}))

(defn intersection
  "Set intersection, rows that are both in left and right are flowed."
  [graph self left right]
  (let [[mgetl] (mem left)
        [mgetr] (mem right)]
    {:deps [left right]
     :flow (flow left (fn [db inserted deleted forward]
                        (let [ridx (mgetr db #{})
                              inserted (eduction (filter ridx) inserted)
                              deleted (eduction (filter ridx) deleted)]
                          (forward db inserted deleted)))
                 right (fn [db inserted deleted forward]
                         (let [lidx (mgetl db #{})
                               inserted (eduction (filter lidx) inserted)
                               deleted (eduction (filter lidx) deleted)]
                           (forward db inserted deleted))))}))

(defn difference
  "Set difference, rows that are in left and not right are flowed."
  [graph self left right]
  (let [[mgetl] (mem left)
        [mgetr] (mem right)]
    {:deps [left right]
     :flow (flow left (fn [db inserted deleted forward]
                        (let [ridx (mgetr db #{})
                              inserted (eduction (remove ridx) inserted)
                              deleted (eduction (remove ridx) deleted)]
                          (forward db inserted deleted)))
                 right (fn [db inserted deleted forward]
                         (let [lidx (mgetl db #{})
                               ;; flip :)
                               inserted2 (eduction (filter lidx) deleted)
                               deleted2 (eduction (filter lidx) inserted)]
                           (forward db inserted2 deleted2))))}))

(defn provide
  "Generic provision node, e.g if your statement results only ever provides rows to insert,
  never flowing - then use this. :const and :lookup would be examples of provide."
  [graph self _ f]
  {:deps []
   :provide f})

(defn runf
  "A dataflow node that runs the callbacks on-insert / on-delete (presumably for side effects). Used for constraints."
  [graph self left on-insert on-delete]
  {:deps [left]
   :flow (flow left
               (fn [db inserted deleted forward]
                 (let [inserted (if (coll? inserted)
                                  (do (run! on-insert inserted) inserted)
                                  (eduction
                                    (map (fn [x] (on-insert x) x)) inserted))
                       deleted (if (coll? deleted)
                                 (do (run! on-delete deleted) deleted)
                                 (eduction
                                   (map (fn [x] (on-delete x) x)) deleted))]
                   (forward db inserted deleted))))})

(defn where
  "A dataflow node that removes rows that do not meet (pred row) before flowing."
  [graph self left pred]
  (let [xf (filter pred)]
    {:deps [left]
     :flow (flow left (fn [db inserted deleted forward]
                        (forward db (eduction xf inserted) (eduction xf deleted))))}))

(defrecord Joined [left right])

(defn expand
  "f is a fn of row to a collection of rows, emitting (Joined parent child) for each child in coll."
  [graph self left f]
  (let [exf
        (fn [rf]
          (fn
            ([acc] (rf acc))
            ([acc row]
             (reduce
               (fn [acc rrow]
                 (rf acc (->Joined row rrow)))
               acc
               (f row)))))]
    {:deps [left]
     :flow (flow left
                 (fn [db inserted deleted forward]
                   (forward db (eduction exf inserted) (eduction exf deleted))))}))

(defn- new-sentinel []
  (Object.))

(defn- index-seek-from-exprs [exprs]
  (let [sentinel (new-sentinel)
        lift-nil-behaviour (fn [f] (fn [row] (if-some [ret (f row)] ret sentinel)))
        fns (mapv (comp lift-nil-behaviour e/row-fn) exprs)
        path (if (empty? fns) (constantly []) (apply juxt fns))]
    (if (seq fns)
      (fn [idx row] (get-in idx (path row)))
      (fn [idx _] (when idx (idx nil))))))

(defn index? [relvar] (#{:hash :btree :unique} (r/head-operator relvar)))
(defn unique? [relvar] (= :unique (r/head-operator relvar)))
(defn hash? [relvar] (= :hash (r/head-operator relvar)))
(defn btree? [relvar] (= :btree (r/head-operator relvar)))
(defn from? [relvar] (= :from (r/head-operator relvar)))

(defn pass-through?
  "If the operator represents pass-through, e.g does not modify the set of rows at all.

  Useful to know if you want to check whether indexes apply."
  [relvar]
  (or (from? relvar)
      (case (r/head-operator relvar)
        :check true
        :req true
        :hash true
        :btree true
        :unique true
        false)))

(defn find-indexes
  ([graph relvar] (find-indexes graph identity relvar))
  ([graph pred relvar]
   (let [relvar (r/unwrap-from (r/to-relvar relvar))
         id (get-id graph relvar)
         {:keys [dependents]} (graph id)]
     (u/iterable-mut-list
       (reduce
         (fn !
           [lst child-id]
           (let [child-node (graph child-id)
                 relvar (:relvar child-node)]
             (cond
               (and (index? relvar) (pred relvar)) (u/add-to-mutable-list lst relvar)
               (pass-through? relvar) (reduce ! lst (:dependents child-node))
               :else lst)))
         (u/mutable-list)
         dependents)))))

(defn- covering-index? [index exprs]
  (let [[_ & i-exprs] (r/head index)]
    (and (<= (count exprs)
             (count i-exprs))
         (= (set exprs) (set (take (count exprs) i-exprs))))))

(defn- enumerate-nested-map-of-sets [m depth]
  (case depth
    0 (eduction cat (vals m))
    1 (eduction cat (vals m))
    2 (eduction (comp (mapcat vals) cat) (vals m))
    (let [xf (apply comp (repeat (- depth 1) (mapcat vals)))]
      (eduction (comp xf cat) (vals m)))))

(defn- enumerate-nested-map-of-maps [m depth]
  (case depth
    0 (vals m)
    1 (vals m)
    2 (eduction (mapcat vals) (vals m))
    (let [xf (apply comp (repeat (- depth 1) (mapcat vals)))]
      (eduction xf (vals m)))))

(defn index-leaf-rows
  "Rows stored at an index leaf. A :unique leaf normally holds a single row,
  but while a deferred unique collision is pending inside a transaction it
  holds a set of rows. Every unique-index consumer reads leaves through this
  accessor."
  [v]
  (cond
    (nil? v) nil
    (set? v) (seq v)
    :else [v]))

(defn- enumerate-unique-rows [m depth]
  (mapcat index-leaf-rows (enumerate-nested-map-of-maps m depth)))

(defn- index-join-seek-fn [covering-index exprs row-exprs]
  (let [[_ & i-exprs] (r/head covering-index)
        exprs (vec exprs)
        row-exprs (vec row-exprs)
        depth (count i-exprs)
        complete (= (count i-exprs) (count exprs))
        sentinel (new-sentinel)
        lift-nil-behaviour (fn [f] (fn [row] (if-some [ret (f row)] ret sentinel)))
        fns (mapv (comp lift-nil-behaviour e/row-fn) row-exprs)
        expr-ord #(reduce-kv (fn [_ i expr] (when (= % expr) (reduced i))) nil exprs)]
    (case (count exprs)
      0 (if (unique? covering-index)
          (fn [idx row] (enumerate-unique-rows idx depth))
          (fn [idx row] (enumerate-nested-map-of-sets idx depth)))
      1 (let [[f] fns]
          (if (unique? covering-index)
            (if complete
              (fn [idx row] (when-some [x (get idx (f row))] (index-leaf-rows x)))
              (fn [idx row] (when-some [m (get idx (f row))] (enumerate-unique-rows m (dec depth)))))
            (if complete
              (fn [idx row] (get idx (f row)))
              (fn [idx row] (when-some [m (get idx (f row))] (enumerate-nested-map-of-sets m (dec depth)))))))
      (let [path (vec (for [expr i-exprs
                            :let [i (expr-ord expr)]
                            :while i
                            :let [f (fns i)]]
                        f))
            remaining-depth (- depth (count path))
            path-fn (apply juxt path)]
        (if (unique? covering-index)
          (if complete
            (fn [idx row] (when-some [x (get-in idx (path-fn row))] (index-leaf-rows x)))
            (fn [idx row] (when-some [m (get-in idx (path-fn row))] (enumerate-unique-rows m remaining-depth))))
          (if complete
            (fn [idx row] (get-in idx (path-fn row)))
            (fn [idx row] (when-some [m (get-in idx (path-fn row))]
                            (enumerate-nested-map-of-sets m remaining-depth)))))))))

(defn- find-sort-btree [graph relvar sorts]
  (let [exprs (mapv first sorts)
        btree (conj relvar (into [:btree] exprs))
        seq-orders (mapv second sorts)
        seq-fn (mapv {:asc seq :desc rseq, nil seq} seq-orders)]
    [btree
     (if (seq seq-fn)
       (fn [idx]
         (let [kvs
               (reduce
                 (fn [kvs f]
                   (mapcat (comp f val) kvs))
                 ((first seq-fn) idx)
                 (rest seq-fn))]
           (mapcat val kvs)))
       (fn [idx] (mapcat val idx)))]))

(defn find-join-index
  "Looks up an index to be used for a join against the exprs, returns a tuple [index-relvar, seek-fn]."
  ([graph left exprs] (find-join-index graph left exprs exprs))
  ([graph left exprs row-exprs]
   (if-some [indexes (seq (find-indexes graph #(covering-index? % exprs) left))]
     (let [score (fn [index]
                   (let [[type & iexprs] (r/head index)
                         depth (double (count iexprs))]
                     (case type
                       :unique (+ depth 0.2)
                       :hash (+ depth 0.1)
                       depth)))
           best (first (sort-by score > indexes))]
       [best (index-join-seek-fn best exprs row-exprs)])
     (let [hash (conj left (into [:hash] exprs))]
       [hash (index-seek-from-exprs row-exprs)]))))

(defrecord JoinColl [left coll])

(defn join-coll
  "Emits (JoinColl row rrows) nodes, like join but always emits a row (e.g for left-join) and the right rows are grouped."
  [graph self left seekl right seekr]
  (let [[mget mset] (mem self)
        [mgetr] (mem right)
        [mgetl] (mem left)
        realise (fn [s] (if (set? s) s (set s)))]
    {:deps [right left]
     :flow (flow
             left (fn [db inserted deleted forward]
                    (let [idx (mget db {})
                          ridx (mgetr db {})

                          adds (u/mutable-list)
                          dels (u/mutable-list)

                          nidx
                          (reduce
                            (fn [idx row]
                              (let [j (idx row)]
                                (if j
                                  (do (u/add-to-mutable-list dels j)
                                      (dissoc idx row))
                                  idx)))
                            idx
                            deleted)

                          nidx
                          (reduce
                            (fn [idx row]
                              (let [j (idx row)]
                                (when j
                                  (u/add-to-mutable-list dels j))
                                (let [nj (->JoinColl row (realise (seekr ridx row)))]
                                  (u/add-to-mutable-list adds nj)
                                  (assoc idx row nj))))
                            nidx
                            inserted)

                          adds (u/iterable-mut-list adds)
                          dels (u/iterable-mut-list dels)

                          db (mset db nidx)]
                      (forward db adds dels)))
             right (fn [db inserted deleted forward]
                     (let [idx (mget db {})
                           lidx (mgetl db {})
                           ridx (mgetr db {})

                           adds (u/mutable-list)
                           dels (u/mutable-list)

                           lrows (into #{} (comp cat (mapcat #(seekl lidx %))) [inserted deleted])

                           nidx
                           (reduce
                             (fn [idx row]
                               (let [j (idx row)
                                     nj (->JoinColl row (realise (seekr ridx row)))]
                                 (if (= j nj)
                                   idx
                                   (do
                                     (when j (u/add-to-mutable-list dels j))
                                     (u/add-to-mutable-list adds nj)
                                     (assoc idx row nj)))))
                             idx
                             lrows)

                           adds (u/iterable-mut-list adds)
                           dels (u/iterable-mut-list dels)

                           db (mset db nidx)]
                       (forward db adds dels))))

     :provide (fn [db] (some-> db mget vals))}))

(defn join [graph self left seekl right seekr]
  (conj
    left
    [join-coll seekl right seekr]
    [expand (fn [{:keys [left coll]}] coll)]
    [transform-unsafe #(update % :left :left)]))

(defn left-join [graph self left seekl right seekr]
  (conj
    left
    [join-coll seekl right seekr]
    [expand (fn [{:keys [left coll]}]
              (if (seq coll)
                coll
                [nil]))]
    [transform-unsafe #(update % :left :left)]))

(defn save-set [graph self left]
  (let [[mget mset] (mem self)]
    {:deps [left]
     :flow (flow left (fn [db inserted deleted forward]
                        (let [os (mget db)
                              s (or os #{})
                              s (transient s)
                              deleted (u/realise-coll deleted)
                              inserted (u/realise-coll inserted)
                              s (reduce disj! s deleted)
                              s (reduce conj! s inserted)
                              ns (persistent! s)
                              db (mset db ns)]
                          (if os
                            (forward db inserted deleted)
                            (forward db ns deleted)))))
     :provide (fn [db] (not-empty (mget db)))}))

(defn save-hash [graph self left fns]
  (let [path (if (empty? fns) (constantly []) (apply juxt fns))
        add-row (fn [m row] (update-in m (path row) u/set-conj row))
        del-row (fn [m row] (u/disjoc-in m (path row) row))
        [mget mset] (mem self)]
    {:deps [left]
     :flow (flow left (fn [db inserted deleted forward]
                        (let [m (mget db)
                              inserted (u/realise-coll inserted)
                              deleted (u/realise-coll deleted)
                              m (reduce del-row m deleted)
                              m (reduce add-row m inserted)
                              db (mset db m)]
                          (forward db inserted deleted))))
     :provide (fn [db] (when-some [m (not-empty (mget db))]
                         (enumerate-nested-map-of-sets m (count fns))))}))

(defn save-btree [graph self left fns]
  (let [path (if (empty? fns) (constantly []) (apply juxt fns))
        sm (sorted-map)
        add-row (fn [m row] (u/update-in2 m sm (path row) u/set-conj row))
        del-row (fn [m row] (u/disjoc-in m (path row) row))
        [mget mset] (mem self)]
    {:deps [left]
     :flow (flow left (fn [db inserted deleted forward]
                        (let [m (mget db sm)
                              deleted (u/realise-coll deleted)
                              inserted (u/realise-coll inserted)
                              m (reduce del-row m deleted)
                              m (reduce add-row m inserted)
                              db (mset db m)]
                          (forward db inserted deleted))))
     :provide (fn [db] (when-some [m (not-empty (mget db))]
                         (enumerate-nested-map-of-sets m (count fns))))}))

(defn ukey-error [left exprs]
  (let [table (r/unwrap-table-key left)]
    (str "Unique constraint violation: " (str/join ", " (map e/safe-expr-str exprs))
         (when table (str " (table: " table ")")))))

(def ^:dynamic *unique-violations* nil)

(defn- unique-remove-row
  "Remove row from the unique index along path ks. A key temporarily holding
  several rows during a transaction is a set; deleting one row leaves the
  others in place, collapsing back to a single row when one remains."
  [m ks row]
  (if-let [[k & more] (seq ks)]
    (if (seq more)
      (if-some [sub (get m k)]
        (let [nsub (unique-remove-row sub more row)]
          (cond
            (nil? nsub) (dissoc m k)
            (and (map? nsub) (empty? nsub)) (dissoc m k)
            :else (assoc m k nsub)))
        m)
      (let [cur (get m k)]
        (cond
          (nil? cur) m
          (set? cur) (let [s (disj cur row)]
                       (cond
                         (empty? s) (dissoc m k)
                         (= 1 (count s)) (assoc m k (first s))
                         :else (assoc m k s)))
          (= cur row) (dissoc m k)
          :else m)))
    m))

(defn save-unique [graph self left fns exprs]
  (let [node-id (id self)
        path (if (empty? fns) (constantly []) (apply juxt fns))
        record-violation!
        (fn [p old-row new-row]
          (if-some [violations *unique-violations*]
            (let [k [node-id p]]
              (when-not (contains? violations k)
                (set! *unique-violations*
                      (assoc violations k
                             {:node-id node-id
                              :relvar left
                              :exprs exprs
                              :old-row old-row
                              :new-row new-row
                              :path p}))))
            (u/raise (ukey-error left exprs)
                     {:relatum.engine/error :unique-key-violation
                      :relvar left
                      :old-row old-row
                      :new-row new-row})))
        replace-fn (fn [old-row row p]
                     (cond
                       (nil? old-row) row
                       (set? old-row) (if (contains? old-row row)
                                        old-row
                                        (do (record-violation! p (first old-row) row)
                                            (conj old-row row)))
                       (= old-row row) old-row
                       :else (do (record-violation! p old-row row)
                                 #{old-row row})))
        add-row (fn [m row]
                  (let [p (path row)]
                    (update-in m p replace-fn row p)))
        del-row (fn [m row] (unique-remove-row m (path row) row))
        [mget mset] (mem self)]
    {:deps [left]
     :flow (flow left (fn [db inserted deleted forward]
                        (let [m (mget db)
                              deleted (u/realise-coll deleted)
                              inserted (u/realise-coll inserted)
                              m (reduce del-row m deleted)
                              m (reduce add-row m inserted)
                              db (mset db m)]
                          (forward db inserted deleted))))
     :provide (fn [db]
                (when-some [m (not-empty (mget db))]
                  (enumerate-unique-rows m (count fns))))}))

(def ^:dynamic *foreign-key-violations* nil)
(def ^:dynamic *foreign-key-cascades* nil)

(defn- bad-fk [left right clause row cascade]
  (when (and (= cascade :delete) *foreign-key-cascades*)
    (set! *foreign-key-cascades* (update *foreign-key-cascades* [left right clause] u/set-conj (dissoc row ::fk))))
  (if *foreign-key-violations*
    (set! *foreign-key-violations* (update *foreign-key-violations* [left right clause] u/set-conj (dissoc row ::fk)))
    (u/raise "Foreign key violation" {:relvar left
                                      :references right
                                      :clause clause
                                      :row (dissoc row ::fk)})))

(defn- good-fk [left right clause row cascade]
  (when (and (= cascade :delete) *foreign-key-cascades*)
    (set! *foreign-key-cascades* (u/disjoc *foreign-key-cascades* [left right clause] (dissoc row ::fk))))
  (when *foreign-key-violations*
    (set! *foreign-key-violations* (u/disjoc *foreign-key-violations* [left right clause] (dissoc row ::fk)))))

(defn fk [graph self left seekl right seekr clause origin references {:keys [cascade]}]
  (let [good #(good-fk origin references clause % cascade)
        bad #(bad-fk origin references clause % cascade)
        on-insert (fn [{row :left
                        :keys [coll]
                        :as m}]
                    (if (empty? coll)
                      (bad row)
                      (good row)))]
    (conj (pop left)
          [runf identity (fn [row]
                           (good row))]
          (peek left)
          [join-coll seekl right seekr]
          [runf on-insert identity]
          [transform-unsafe :left])))

(defn- flow-noop [db & _]
  db)

(defn- flow-pass [db inserted deleted forward]
  (forward db inserted deleted))

(defn add-implicit-joins [thunk & remainder]
  (binding [e/*env-deps* #{}
            e/*implicit-joins* #{}]
    (let [relvar (thunk)
          env-deps e/*env-deps*
          joins e/*implicit-joins*

          join-statements
          (mapv (fn [[relvar clause :as jk]]
                  [:join-as-coll relvar clause jk {:unsafe true}]) joins)

          env-join
          (when (seq env-deps)
            [:left-join
             (conj [[:from ::e/Env]] [:select [::e/env [select-keys ::e/env env-deps]]])
             {}])

          without-cols
          (if (seq env-deps)
            [::e/env]
            [])

          without-cols (into without-cols joins)]

      (if (or (seq join-statements) env-join)
        (let [left (r/left relvar)
              head (r/head relvar)
              left (if env-join (conj left env-join) left)
              left (reduce conj left join-statements)
              left (conj left head)
              left (reduce conj left remainder)]
          (conj left (into [:without-unsafe] without-cols)))
        (reduce conj relvar remainder)))))

(defn- join-merge [{:keys [left, right]}] (conj left right))

(defn- add-join [left right clause graph]
  (add-implicit-joins
    (fn []
      (let [[left seekl] (find-join-index graph left (keys clause) (vals clause))
            [right seekr] (find-join-index graph right (vals clause) (keys clause))]
        (conj left [join seekl right seekr] [transform join-merge])))))

(defn- add-left-join [left right clause graph]
  (add-implicit-joins
    (fn []
      (let [[left seekl] (find-join-index graph left (keys clause) (vals clause))
            [right seekr] (find-join-index graph right (vals clause) (keys clause))]
        (conj left
              [left-join seekl right seekr]
              [transform join-merge])))))

(defn- project-fn [kvec]
  (case (count kvec)
    0 (constantly {})
    #(select-keys % kvec)))

(defn- retain-fn
  "Project rows to the retained columns, preserving row key order."
  [cols]
  (let [cset (if (set? cols) cols (set cols))]
    (fn retain-row [row]
      (if (map? row)
        (reduce-kv (fn [m k v] (if (contains? cset k) (assoc m k v) m)) {} row)
        row))))

(defn- pass [graph _ left]
  {:deps [left]
   :flow (flow left flow-pass)})

(defrecord Grouped [group value])

(defn bind-group
  [binding f]
  (fn [{:keys [group value]}]
    (assoc group binding (f value))))

(defn group [graph self left cols elfn]
  (let [cols (vec (distinct cols))
        group-fn (if (empty? cols) (constantly []) (apply juxt cols))
        ;; zipmap reorders keys from 9 entries up, while jolt maps keep
        ;; reduce-assoc insertion order past 64 keys (and it benches faster)
        group->row (fn [vs] (reduce (fn [m [k v]] (assoc m k v)) {} (map vector cols vs)))
        adder (if (= identity elfn)
                (fn [idx row changed]
                  (let [group (group-fn row)
                        eset (idx group #{})
                        nset (conj eset row)]
                    (if (same-size? eset nset)
                      idx
                      (do (u/add-to-mutable-set changed group)
                          (assoc idx group nset)))))
                (fn [idx row changed]
                  (let [group (group-fn row)
                        [rows eset] (idx group)
                        nrows (u/set-conj rows row)
                        ;; values are refcounted, not set-members: two rows
                        ;; may hold the same value, and deleting one must
                        ;; leave the other's value in place
                        nset (if-some [v (elfn row)] (update eset v (fnil inc 0)) eset)]
                    (if (same-size? nrows rows)
                      idx
                      (do (u/add-to-mutable-set changed group)
                          (assoc idx group [nrows nset]))))))
        deleter (if (= identity elfn)
                  (fn [idx row changed]
                    (let [group (group-fn row)
                          eset (idx group #{})
                          nset (disj eset row)]
                      (if (same-size? eset nset)
                        idx
                        (do (u/add-to-mutable-set changed group)
                            (if (empty? nset)
                              (dissoc idx group)
                              (assoc idx group nset))))))
                  (fn [idx row changed]
                    ;; deleting from a group with no entry is a no-op, like
                    ;; the identity branch's (disj #{} row)
                    (if-some [entry (idx (group-fn row))]
                      (let [group (group-fn row)
                            [rows eset] entry
                            nrows (disj rows row)
                            nset (if-some [v (elfn row)]
                                   (let [n (dec (or (eset v) 1))]
                                     (if (pos? n) (assoc eset v n) (dissoc eset v)))
                                   eset)]
                        (if (same-size? nrows rows)
                          idx
                          (do (u/add-to-mutable-set changed group)
                              (if (empty? nrows)
                                (dissoc idx group)
                                (assoc idx group [nrows nset])))))
                      idx)))

        sfn (if (= identity elfn)
              identity
              #(nth % 1))

        [mget mset] (mem self)]
    {:deps [left]
     :flow (flow
             left
             (fn [db inserted deleted forward]
               (let [idx (mget db {})

                     changed (u/mutable-set)

                     nidx (reduce #(deleter %1 %2 changed) idx deleted)
                     nidx (reduce #(adder %1 %2 changed) nidx inserted)
                     db (mset db nidx)

                     changed (u/iterable-mut-set changed)

                     deleted
                     (eduction
                       (keep
                         (fn [group]
                           (when-some [entry (idx group)]
                             (->Grouped (group->row group) (sfn entry)))))
                       changed)

                     inserted
                     (eduction
                       (keep
                         (fn [group]
                           (when-some [entry (nidx group)]
                             (->Grouped (group->row group) (sfn entry)))))
                       changed)]
                 (forward db inserted deleted))))
     :provide
     (fn [db]
       (when-some [idx (mget db)]
         (eduction (map (fn [[group entry]] (->Grouped (group->row group) (sfn entry)))) idx)))}))

(defn sorted-group [graph self left cols elfn]
  (let [cols (vec (distinct cols))
        group-fn (if (empty? cols) (constantly []) (apply juxt cols))
        group->row (fn [vs] (reduce (fn [m [k v]] (assoc m k v)) {} (map vector cols vs)))

        add-row (fn [coll row]
                  (if coll
                    (update coll (elfn row) u/set-conj row)
                    (update (sorted-map) (elfn row) u/set-conj row)))
        rem-row (fn [coll row]
                  (if coll
                    (u/disjoc coll (elfn row) row)
                    (sorted-map)))

        adder (fn [idx row changed]
                (let [group (group-fn row)
                      ev (idx group)
                      nv (add-row ev row)]
                  (if (identical? ev nv)
                    idx
                    (do
                      (u/add-to-mutable-set changed group)
                      (assoc idx group nv)))))

        deleter (fn [idx row changed]
                  (let [group (group-fn row)
                        ev (idx group)
                        nv (rem-row ev row)]
                    (if (identical? ev nv)
                      idx
                      (do
                        (u/add-to-mutable-set changed group)
                        (if (empty? nv)
                          (dissoc idx group)
                          (assoc idx group nv))))))

        sfn identity
        [mget mset] (mem self)]
    {:deps [left]
     :flow (flow
             left
             (fn [db inserted deleted forward]
               (let [idx (mget db {})

                     changed (u/mutable-set)

                     nidx (reduce #(deleter %1 %2 changed) idx deleted)
                     nidx (reduce #(adder %1 %2 changed) nidx inserted)
                     db (mset db nidx)

                     changed (u/iterable-mut-set changed)

                     deleted
                     (eduction
                       (keep
                         (fn [group]
                           (when-some [entry (idx group)]
                             (->Grouped (group->row group) (sfn entry)))))
                       changed)

                     inserted
                     (eduction
                       (keep
                         (fn [group]
                           (when-some [entry (nidx group)]
                             (->Grouped (group->row group) (sfn entry)))))
                       changed)]

                 (forward db inserted deleted))))
     :provide (fn [db]
                (when-some [idx (mget db)]
                  (eduction (map (fn [[group entry]] (->Grouped (group->row group) (sfn entry)))) idx)))}))

(defn row-count
  "A relic agg function that can be used in :agg expressions to calculate the number of rows in a relation."
  ([]
   {:default 0
    :custom-node (fn [left cols [binding]]
                   (conj left
                         [group cols identity]
                         [transform-unsafe (bind-group binding count)]))})
  ([expr]
   (let [f (e/row-fn [:if expr :%])]
     {:default 0
      :custom-node (fn [left cols [binding]]
                     (conj left
                           [group cols f]
                           [transform-unsafe (bind-group binding count)]))})))

(defn max-by [expr]
  (let [f (e/row-fn expr)
        rf (fn
             ([] nil)
             ([a] a)
             ([a b]
              (cond
                (nil? a) b
                (nil? b) a
                :else
                (let [n (compare (f a) (f b))]
                  (if (< n 0)
                    b
                    a)))))]
    {:combiner rf
     :reducer (fn [rows] (reduce rf rows))}))

(defn min-by [expr]
  (let [f (e/row-fn expr)
        rf (fn
             ([] nil)
             ([a] a)
             ([a b]
              (cond
                (nil? a) b
                (nil? b) a
                :else
                (let [n (compare (f a) (f b))]
                  (if (< n 0)
                    a
                    b)))))]
    {:combiner rf
     :reducer (fn [rows] (reduce rf rows))}))

(defn- comp-complete [aggregate-map f]
  (if-some [f2 (:complete aggregate-map)]
    (assoc aggregate-map :complete (comp f f2))
    (assoc aggregate-map :complete f)))

(defn max-agg [expr]
  (comp-complete (max-by expr) (e/row-fn expr)))

(defn min-agg [expr]
  (comp-complete (min-by expr) (e/row-fn expr)))

;; --
;; agg expressions e.g [rel/sum :foo]

(defn- agg-expr-agg [expr]
  (cond
    (map? expr) expr

    (#{count 'count `count} expr) (row-count)

    (fn? expr) (expr)

    (vector? expr)
    (let [[f & args] expr]
      (cond
        (#{count 'count `count} f) (apply row-count args)
        (#{min 'min `min} f) (apply min-agg args)
        (#{max 'max `max} f) (apply max-agg args)
        :else (apply f args)))

    :else (throw (ex-info "Not a valid agg form, expected a agg function or vector" {:expr expr}))))

;; --
;;

(defn- assert-agg-binding [binding]
  (assert (keyword? binding) "Only keyword bindings are not permitted for agg forms")
  (assert (keyword? binding) "* bindings are not permitted for agg forms"))

(defn- agg-form-fn [form]
  (let [[binding expr] form
        {:keys [combiner reducer complete]} (agg-expr-agg expr)]
    (assert-agg-binding binding)
    {:complete (if complete (fn [m] (update m binding complete)) identity)
     :combiner
     (fn [m a b] (assoc m binding (combiner (binding a) (binding b))))
     :reducer
     (fn [m rows] (assoc m binding (reducer rows)))}))

(defn- agg-fns [forms]
  (case (count forms)
    1
    (let [[binding expr] (first forms)
          agg (agg-expr-agg expr)]
      (assoc agg :merger #(assoc %1 binding %2)))
    (let [fs (mapv agg-form-fn forms)
          reducer-fns (mapv :reducer fs)
          combiner-fns (mapv :combiner fs)
          complete-fns (mapv :complete fs)]
      {:complete (fn [m] (reduce (fn [m f] (f m)) m complete-fns))
       :reducer (fn [rows] (reduce (fn [m reducer-fn] (reducer-fn m rows)) {} reducer-fns))
       :combiner (fn [a b] (reduce (fn [m combiner-fn] (combiner-fn m a b)) {} combiner-fns))})))

(defn generic-agg [graph self left cols aggs]
  (let [key-fn (project-fn cols)
        key-xf (map key-fn)
        {:keys [reducer combiner complete merger]} (agg-fns aggs)
        complete (or complete identity)
        merge-fn (or merger merge)
        [mget mset] (mem self)]
    (if *no-mat*
      ;; Cold query: evaluate in a single pass without building an incremental
      ;; AggIndexNode tree. Still handles multiple flow firings (e.g. from
      ;; :union) by tracking accumulated rows and retracting prior output.
      {:deps [left]
       :flow (flow
               left
               (fn [db inserted deleted forward]
                 (let [prev (mget db)
                       rows (if prev
                              (let [s (transient (if (set? (:rows prev))
                                                   (:rows prev)
                                                   (set (:rows prev))))
                                    s (if (seq deleted) (reduce disj! s deleted) s)
                                    s (if (seq inserted) (reduce conj! s inserted) s)]
                                (persistent! s))
                              (cond
                                (nil? inserted) #{}
                                (set? inserted) inserted
                                :else (vec (distinct inserted))))
                       out (if (empty? cols)
                             (if (seq rows)
                               [(merge-fn {} (complete (reducer rows)))]
                               [])
                             (mapv (fn [[k grp]]
                                     (merge-fn k (complete (reducer grp))))
                                   (group-by key-fn rows)))
                       db (mset db {:rows rows :out out})]
                   (if prev
                     (forward db out (:out prev))
                     (if (seq out)
                       (forward db out nil)
                       db)))))}
      (let [empty-idx (gai/index key-fn reducer combiner complete merge-fn 32)
            get-row (fn [idx k] (when-some [{:keys [indexed-row]} (gai/get-tree idx k)] @indexed-row))]
        {:deps [left]
         :flow (flow
                 left
                 (fn [db inserted deleted forward]
                   (let [idx (mget db empty-idx)
                         deleted (u/realise-coll deleted)
                         inserted (u/realise-coll inserted)
                         ks (into #{} key-xf deleted)
                         ks (into ks key-xf inserted)
                         nidx (reduce gai/unindex-row idx deleted)
                         nidx (reduce gai/index-row nidx inserted)
                         db (mset db nidx)
                         old-rows
                         (eduction
                           (keep (partial get-row idx))
                           ks)
                         new-rows
                         (eduction
                           (keep (partial get-row nidx))
                           ks)]
                     (forward db new-rows old-rows))))
         :provide (fn [db]
                    (when-some [idx (mget db)]
                      (eduction (map (fn [{:keys [indexed-row]}] @indexed-row)) (gai/row-trees idx))))}))))

(defn- get-custom-agg-node [left cols [_ expr :as agg]]
  (when-some [n (:custom-node (agg-expr-agg expr))]
    (n left cols agg)))

(defn agg* [graph self left cols aggs]
  (if (empty? aggs)
    (conj left [transform (project-fn (vec (distinct cols)))])
    (let [col-set (set cols)
          cols (vec (distinct cols))
          join-clause (zipmap cols cols)
          _ (run! (fn [[binding]]
                    (when (contains? col-set binding)
                      (u/raise "Cannot bind aggregate to a grouping key"))) aggs)
          [custom-nodes standard-aggs] ((juxt keep remove) #(get-custom-agg-node left cols %) aggs)]
      (cond
        (empty? custom-nodes) (conj left [generic-agg cols standard-aggs])
        (and (= 1 (count custom-nodes)) (empty? standard-aggs)) (first custom-nodes)
        :else
        (let [joins (concat (for [node custom-nodes]
                              [:join node join-clause])
                            (when (seq standard-aggs)
                              [[:join (conj left [generic-agg cols standard-aggs]) join-clause]]))
              left (conj left (into [:select] cols))
              left (reduce conj left joins)]
          left)))))

(defn agg [graph self left cols aggs]
  (if (empty? cols)
    (let [agg (conj left [agg* cols aggs])
          bind-default (fn [m [binding expr]]
                         (assert-agg-binding binding)
                         (let [d (:default (agg-expr-agg expr))]
                           (assoc m binding d)))
          default-row (reduce bind-default {} aggs)]
      [[:const [default-row]] [:left-join agg]])
    (conj left [agg* cols aggs])))

(defn lookup [graph self _ index path]
  (let [path (vec path)
        [iget] (mem index)]
    (when-not (graph (id index))
      (u/raise ":lookup used but index is not materialized" {:index index}))
    (when-not (= (count path) (dec (count (r/head index))))
      (u/raise ":lookup path length must currently match indexed expressions"))
    {:provide
     (fn [db]
       (when-some [i (iget db)]
         (let [v (get-in i path)]
           (if (unique? index)
             (index-leaf-rows v)
             v))))}))

(defn- require-set
  "Certain functions will require that an intermediate relvar is materialized as a set.

  Returns a (potentially new) relvar that ensures mget will return a set of rows at all times."
  [relvar]
  (if (empty? relvar)
    relvar
    (case (r/operator (r/head relvar))
      :set relvar
      (if (r/unwrap-table-key relvar)
        relvar
        (conj relvar [:set])))))

(defn- relvar-or-dual [relvar]
  (if (empty? relvar)
    [[:const [{}]]]
    relvar))

(defn- selection-deps
  "The projection keys of a :select, in written order: plain columns where
  they stand and a computed binding's columns where it stands, first
  occurrence only."
  [selections]
  (vec (distinct
         (into []
               (mapcat (fn [s] (if (vector? s) (extend-form-cols s) [s])))
               selections))))

;; ---------------------------------------------------------------------------
;; column pruning
;;
;; Rows are schema-free maps, so a query pipeline is rewritten backwards from
;; its consumers to insert internal [:retain cols] projections. The public
;; relvar value stays the graph key (it aliases the rewritten pipeline), so
;; materialized/watched query identity is unchanged. Pruning is not pushed
;; below aggregates: relations are sets of rows, and dropping a column before
;; an aggregate can collapse rows that the aggregate should count separately.

(def ^:private retain-all :relatum.engine.retain/all)

(defn- all-cols? [c] (= retain-all c))

(defn- cols-union [a b]
  (cond
    (all-cols? a) retain-all
    (all-cols? b) retain-all
    :else (into (set a) b)))

(defn- expr-cols
  "Columns an expression reads, or retain-all when it can read the whole row
  or reaches into an implicit join."
  [expr]
  (letfn [(merge-cols [a b]
            (cond
              (all-cols? a) retain-all
              (all-cols? b) retain-all
              :else (into a b)))
          (walk [x]
            (cond
              (fn? x) retain-all
              (keyword? x) (if (= :% x) retain-all #{x})
              (vector? x)
              (if (empty? x)
                #{}
                (let [[f & args] x]
                  (cond
                    (identical? f e/sub-select) retain-all
                    (identical? f e/sub-select-first) retain-all
                    (identical? f e/env) retain-all
                    (or (= f :_ ) (= f :relatum.engine/esc)) #{}
                    (or (= f :?) (= f :relatum.engine/nil-safe)
                        (= f :!) (= f :relatum.engine/unsafe))
                    (reduce merge-cols #{} (map walk (rest args)))
                    (or (= f :and) (= f :or) (= f :not) (= f :if))
                    (reduce merge-cols #{} (map walk args))
                    (= f :relatum.engine/get)
                    (let [[k] args]
                      (cond
                        (= :% k) retain-all
                        (keyword? k) #{k}
                        :else retain-all))
                    :else
                    (reduce merge-cols #{} (map walk args)))))
              :else #{}))]
    (if (fn? expr)
      retain-all
      (walk expr))))

(defn- expr-cols-union [exprs]
  (reduce (fn [acc ex] (cols-union acc (expr-cols ex))) #{} exprs))

(defn- retain-step? [step]
  (and (vector? step) (seq step) (= :retain (first step))))

(defn- append-retain [relvar cols]
  (if (all-cols? cols)
    relvar
    (if (and (retain-step? (peek relvar))
             (= (set (second (peek relvar))) (set cols)))
      relvar
      (conj relvar [:retain (vec (sort-by str cols))]))))

(defn- guaranteed-bound-cols
  "Columns unconditionally overwritten by a binding form. Single-keyword
  bindings (other than :*) always overwrite that column; multi-key vector
  bindings use overwrite-keys, which keeps an input key when the expression
  omits it or returns nil."
  [binding]
  (if (and (keyword? binding)
           (not= binding :*)
           (not= binding :relatum.engine/*))
    #{binding}
    #{}))

(defn- sort-spec-expr [spec]
  (if (and (sequential? spec) (seq spec)) (first spec) spec))

(declare prune-relvar*)

(defn- graph-node? [graph relvar]
  (some? (get-node graph relvar)))

(defn- maybe-retain [relvar cols emit-retain?]
  (if (and emit-retain? (not (all-cols? cols)))
    (append-retain relvar (set cols))
    relvar))

(defn- prune-relvar* [graph relvar required emit-retain?]
  (if (or (empty? relvar) (not (vector? relvar)))
    relvar
    (let [prefix (subvec relvar 0 (dec (count relvar)))
          step (peek relvar)
          op (when (vector? step) (first step))]
      (if-not (and (vector? step) (seq step))
        relvar
        (case op
          :retain
          (let [cols (set (second step))
                req (if (all-cols? required) cols (set required))
                p (if (empty? prefix) prefix (prune-relvar* graph prefix req false))]
            (maybe-retain p req emit-retain?))

          :from
          (let [[_ target] step
                target-r (when (and (vector? target) (not (keyword? target)))
                           (r/to-relvar target))
                ;; a nested target that is already a graph node (materialized or
                ;; shared) is kept by reference and only projected after the
                ;; step; only inline relvars are pruned in place
                base (if (and (some? target-r)
                              (not (graph-node? graph target-r)))
                       [[:from (prune-relvar* graph target-r required emit-retain?)]]
                       [[:from target]])]
            (maybe-retain base required emit-retain?))

          (:table :const :lookup)
          (maybe-retain [step] required emit-retain?)

          (:where :where*)
          (if (all-cols? required)
            (let [p (if (empty? prefix) prefix (prune-relvar* graph prefix retain-all true))]
              (conj p step))
            (let [reads (expr-cols-union (vec (rest step)))
                  in-req (if (all-cols? reads)
                           retain-all
                           (into (set required) reads))
                  p (if (empty? prefix) prefix (prune-relvar* graph prefix in-req true))]
              (maybe-retain (conj p step) required emit-retain?)))

          (:without :without-unsafe)
          (if (all-cols? required)
            (let [p (if (empty? prefix) prefix (prune-relvar* graph prefix retain-all true))]
              (conj p step))
            (let [dropped (set (rest step))
                  req (set required)
                  in-req (into #{} (remove dropped) req)
                  p (if (empty? prefix) prefix (prune-relvar* graph prefix in-req true))]
              (maybe-retain (conj p step) req emit-retain?)))

          (:select :select-unsafe)
          (let [selections (vec (rest step))
                deps (selection-deps selections)
                has-ext? (boolean (some vector? selections))
                refs (reduce
                       (fn [acc s]
                         (cond
                           (keyword? s) (cols-union acc #{s})
                           (vector? s)
                           (let [[b ex] s
                                 ;; multi-key vector bindings use overwrite-keys,
                                 ;; which falls back to input keys when omitted
                                 fallback (if (coll? b) (set b) #{})]
                             (cols-union acc (cols-union fallback (expr-cols ex))))
                           :else retain-all))
                       #{}
                       selections)
                in-req (if (all-cols? refs) retain-all refs)
                ;; Plain keyword :select already transforms & deduplicates its
                ;; input directly, so do not stack a redundant :retain right
                ;; before it; when :select computes extensions, prune before
                ;; the extension so unread-column edits cancel first.
                p (if (empty? prefix) prefix (prune-relvar* graph prefix in-req has-ext?))
                r (conj p step)]
            (if (or (all-cols? required)
                    (= (set deps) (set required)))
              r
              (maybe-retain r required emit-retain?)))

          (:extend :extend-unsafe :expand)
          (let [exts (vec (rest step))
                new-cols (reduce (fn [s ex] (into s (guaranteed-bound-cols (first ex)))) #{} exts)
                reads (reduce (fn [acc ex]
                                (cols-union acc (expr-cols (second ex))))
                              #{} exts)]
            (if (all-cols? required)
              (let [p (if (empty? prefix) prefix (prune-relvar* graph prefix retain-all true))]
                (conj p step))
              (let [req (set required)
                    in-req (if (all-cols? reads)
                             retain-all
                             (cols-union (into #{} (remove new-cols) req) reads))
                    p (if (empty? prefix) prefix (prune-relvar* graph prefix in-req true))]
                (maybe-retain (conj p step) req emit-retain?))))

          (:join :left-join)
          (let [pairs0 (vec (partition-all 2 (rest step)))
                n (count pairs0)
                prune-right (fn [right req]
                              (if (and (all-cols? req) (keyword? right))
                                right
                                (let [right-r (r/to-relvar right)
                                      rp (if (graph-node? graph right-r)
                                           (maybe-retain right-r req true)
                                           (prune-relvar* graph right-r req true))]
                                  (if (= rp right-r) right rp))))
                [in-req pairs] (reduce
                                 (fn [[req acc] i]
                                   (let [[right clause] (nth pairs0 i)
                                         lreads (expr-cols-union (keys clause))
                                         rreads (expr-cols-union (vals clause))]
                                     (if (all-cols? req)
                                       (let [rp (prune-right right retain-all)]
                                         [retain-all (conj acc
                                                           (if (some? clause)
                                                             [rp clause]
                                                             [rp]))])
                                       (let [rreq (if (all-cols? rreads)
                                                    retain-all
                                                    (cols-union (set req) rreads))
                                             lreq (if (all-cols? lreads)
                                                    retain-all
                                                    (cols-union (set req) lreads))
                                             rp (prune-right right rreq)]
                                         [lreq (conj acc
                                                     (if (some? clause)
                                                       [rp clause]
                                                       [rp]))]))))
                                 [required []]
                                 (range (dec n) -1 -1))
                pairs' (mapcat identity (reverse pairs))
                step' (into [op] pairs')
                p (if (empty? prefix) prefix (prune-relvar* graph prefix in-req true))
                r (conj p step')]
            (maybe-retain r required emit-retain?))

          :agg
          ;; relations are sets: projecting away distinguishing columns before
          ;; a count/sum/... would merge rows the aggregate must see separately
          (let [p (if (empty? prefix) prefix (prune-relvar* graph prefix retain-all true))
                r (conj p step)]
            (maybe-retain r required emit-retain?))

          :sort
          (if (all-cols? required)
            (let [p (if (empty? prefix) prefix (prune-relvar* graph prefix retain-all true))]
              (conj p step))
            (let [sorts (rest step)
                  reads (expr-cols-union (mapv sort-spec-expr sorts))
                  in-req (if (all-cols? reads)
                           retain-all
                           (into (set required) reads))
                  p (if (empty? prefix) prefix (prune-relvar* graph prefix in-req true))]
              (maybe-retain (conj p step) required emit-retain?)))

          :sort-limit
          ;; like :agg, limiting is cardinality-sensitive: pruning before the
          ;; limit can collapse rows and change which rows consume the limit
          (let [p (if (empty? prefix) prefix (prune-relvar* graph prefix retain-all true))
                r (conj p step)]
            (maybe-retain r required emit-retain?))

          (:qualify :rename :set :hash :btree :unique :check :req :fk
           :constrain :intersection :union :difference)
          ;; pass-through/constraint/index boundaries keep their full rows
          (let [p (if (empty? prefix) prefix (prune-relvar* graph prefix retain-all true))
                r (conj p step)]
            (maybe-retain r required emit-retain?))

          ;; unknown/internal operator: leave this relvar untouched
          relvar)))))

(defn- prune-relvar [graph relvar required]
  (prune-relvar* graph relvar required true))

(defn- retain-anywhere? [x]
  (cond
    (retain-step? x) true
    (vector? x) (boolean (some retain-anywhere? x))
    :else false))

(def ^:private ^:dynamic *prune-target* nil)

(defn- save-view [graph self index view-fn]
  (let [sid (id self)
        [mget] (mem index)]
    {:deps [index]
     :flow
     (flow
       index
       (fn [db inserted deleted forward]
         (let [idx (mget db)
               v (when idx (view-fn idx))
               db (assoc-in db [sid :view] v)]
           (forward db inserted deleted))))}))

(defn- save-limited-view [graph self index view-fn]
  (let [sid (id self)
        [mget] (mem index)]
    {:deps [index]
     :provide (fn [db] (get-in db [sid :view]))
     :flow
     (flow
       index
       (fn [db inserted deleted forward]
         (let [idx (mget db)
               new-v (if idx (vec (view-fn idx)) [])
               old-v (get-in db [sid :view])]
           (if (and (some? old-v) (= new-v old-v))
             db
             (let [new-set (set new-v)
                   old-set (get-in db [sid ::view-set] #{})
                   added (into [] (remove #(contains? old-set %)) new-set)
                   removed (into [] (remove #(contains? new-set %)) old-set)
                   db (-> db
                          (assoc-in [sid :view] new-v)
                          (assoc-in [sid ::view-set] new-set))]
               (if (and (empty? added) (empty? removed))
                 db
                 (forward db added removed)))))))}))

(defn where-plans
  [graph relvar exprs]
  (let [indexes (find-indexes graph relvar)
        init [{:relvar relvar}]]
    (if (empty? indexes)
      [{:type :scan
        :relvar relvar
        :exprs exprs}]
      (letfn [(indexed-expr? [index expr]
                (let [[_ & iexprs] (r/head index)]
                  (some #(= expr %) iexprs)))

              (with-expr [expr] (filter #(indexed-expr? % expr) indexes))

              (init? [alts] (= alts init))

              (same-index? [a b] (= (:index a) (:index b)))

              (test->expr [test row-expr const-expr]
                (case test
                  := [= row-expr const-expr]
                  :< [e/< row-expr const-expr]
                  :> [e/> row-expr const-expr]
                  :<= [e/<= row-expr const-expr]
                  :>= [e/>= row-expr const-expr]))

              (multi-test->or [test row-expr cases]
                (into [:or] (map #(test->expr test row-expr %)) cases))

              (lookup-key->exprs [lk]
                (for [[t m] lk
                      [k vs] m]
                  (if (= 1 (count vs))
                    (test->expr t k (first vs))
                    (multi-test->or t k vs))))

              (merge-test [l1 test m]
                (case test
                  := (update-in l1 [:key test] (partial merge-with set/intersection) m)
                  (:< :<=)
                  (reduce-kv (fn [l1 row-expr vs]
                               (assert (= 1 (count vs)))
                               (let [v (first vs)
                                     key (:key l1)
                                     ov (first (get (get key test) row-expr))
                                     lowest (if (nil? ov) v (if (e/< v ov) v ov))]
                                 (assoc-in l1 [:key test row-expr] #{lowest})))
                             l1 m)
                  (:> :>=)
                  (reduce-kv (fn [l1 row-expr vs]
                               (assert (= 1 (count vs)))
                               (let [v (first vs)
                                     key (:key l1)
                                     ov (first (get (get key test) row-expr))
                                     highest (if (nil? ov) v (if (e/< ov v) v ov))]
                                 (assoc-in l1 [:key test row-expr] #{highest})))
                             l1 m)))

              (merge-tests [l1 l2]
                (reduce-kv merge-test l1 (:key l2)))

              (merge-lookup [l1 l2]
                (if (same-index? l1 l2)
                  (-> l1
                      (merge-tests l2)
                      (merge-scan l2))
                  (merge-scan l1 {:type :scan
                                  :relvar relvar
                                  :exprs (into [] cat [(lookup-key->exprs (:key l2))
                                                       (:exprs l2)])})))

              (merge-scan [s1 s2]
                (update s1 :exprs (fnil into []) (:exprs s2)))

              (merge-fn [t t2]
                (case [t t2]
                  [:scan :scan] merge-scan
                  [:scan :lookup] (fn [s l] (update l :exprs (fn [e] (into (or e []) (:exprs s)))))
                  [:lookup :lookup] merge-lookup
                  [:lookup :scan] #(update %1 :exprs (fnil into []) (:exprs %2))
                  (if (nil? t)
                    (fn [a b] b)
                    merge-scan)))

              (merge-op [op1 op2]
                ((merge-fn (:type op1) (:type op2)) op1 op2))

              (contains-const [expr]
                (let [[_ c _] expr]
                  (e/unwrap-const c)))

              (merge-with-alts [alts ops]
                (for [i ops
                      alt alts
                      :let [o (merge-op alt i)]
                      :when o]
                  o))

              (optimise [alts expr]
                (cond

                  (e/destructure-const-test expr)
                  (let [{t :test
                         row-expr :row
                         const-expr :const} (e/destructure-const-test expr)
                        indexes (with-expr row-expr)

                        ops (if (seq indexes)
                              (for [i indexes]
                                {:type :lookup
                                 :index i
                                 :key {t {row-expr #{const-expr}}}})
                              [{:type :scan
                                :relvar relvar
                                :exprs [expr]}])]
                    ops)

                  (= :and (e/operator expr))
                  (let [[_ & exprs] expr]
                    (reduce #(merge-with-alts %1 (optimise %1 %2)) alts exprs))

                  (and (= contains? (e/operator expr))
                       (init? alts)
                       (set? (contains-const expr)))
                  (let [[_ _ d] expr
                        indexes (with-expr d)
                        c (contains-const expr)
                        c-set (set c)]
                    (if (seq indexes)
                      (for [i indexes]
                        {:type :lookup
                         :index i
                         :key {:= {d c-set}}})
                      [{:type :scan
                        :relvar relvar
                        :exprs [expr]}]))

                  :else [{:type :scan
                          :relvar relvar
                          :exprs [expr]}]))]
        (reduce #(merge-with-alts %1 (optimise %1 %2)) init exprs)))))

(defn plan-score [plan]
  (case (:type plan)
    :lookup
    (let [{:keys [index key]} plan
          index-type (r/head-operator index)

          eq-mul (case index-type
                   :unique 2.01
                   :hash 2.0
                   :btree 1.0)

          sort-mul (case index-type
                     :btree 3.0
                     1.0)

          test-term-score
          (fn [test]
            (case test
              := eq-mul
              :< sort-mul
              :<= sort-mul
              :> sort-mul
              :>= sort-mul))

          indexed-term-score
          (reduce-kv (fn [n test m]
                       (+ n (* (test-term-score test) (count m))))
                     0.0 key)]
      indexed-term-score)
    0.0))

(defn choose-plan [alts]
  (let [best (reduce (fn [a b]
                       (if (< (plan-score a) (plan-score b))
                         b
                         a))
                     (first alts) (rest alts))]
    best))

(declare count-shortcut-info)

(defn- plan-reason [plan]
  (case (:type plan)
    :lookup
    (let [idx (:index plan)
          itype (r/head-operator idx)
          exprs (vec (rest (r/head idx)))
          residual (count (:exprs plan))]
      (str "lookup via " (if (keyword? itype) (name itype) (str itype))
           " index on " (pr-str exprs)
           (when (pos? residual)
             (str " (+ " residual " residual filter" (when (> residual 1) "s") ")"))))
    :scan (or (:reason plan)
              "scan (no maintained index covers a constant predicate)")
    "plan"))

(defn- explain-join-side [graph relvar exprs]
  (let [exprs (vec exprs)]
    (if-some [indexes (seq (find-indexes graph #(covering-index? % exprs) relvar))]
      (let [score (fn [index]
                    (let [[type & iexprs] (r/head index)
                          depth (double (count iexprs))]
                      (case type
                        :unique (+ depth 0.2)
                        :hash (+ depth 0.1)
                        depth)))
            best (first (sort-by score > indexes))]
        {:index best :reused true :exprs exprs})
      {:index (conj relvar (into [:hash] exprs)) :reused false :exprs exprs})))

(defn explain
  "Read-only query plan explanation. Returns a data map:

    {:query query
     :materialized bool
     :count-shortcut {...}|nil
     :where [{:step i
              :exprs [...]
              :plan chosen-plan
              :type :lookup|:scan
              :index index-relvar|nil
              :score score
              :reason \"...\"
              :residual-exprs [...]
              :predicates [{:expr e :plan ... :type ... :index ... :score ...} ...]
              :alternatives [{:plan p :type ... :index ... :score ... :chosen bool :reason \"...\"} ...]}
             ...]
     :steps [...]}

  Only reads the database's materialized graph; it never materializes or
  mutates anything. Built directly on where-plans/plan-score/choose-plan."
  [db query]
  (let [graph (w/get-graph db)
        relvar (r/to-relvar query)
        steps (if (vector? relvar) (vec relvar) [])
        plans-for (fn [base exprs]
                    (if (seq base)
                      (where-plans graph base exprs)
                      [{:type :scan :relvar base :exprs exprs}]))
        chosen-entry (fn [base exprs scan-only?]
                       (let [plans (if scan-only?
                                     [{:type :scan
                                       :relvar base
                                       :exprs exprs
                                       :reason "scan (:where* bypasses index planning)"}]
                                     (plans-for base exprs))
                             chosen (choose-plan plans)
                             alts (->> plans
                                       (sort-by plan-score >)
                                       (mapv (fn [p]
                                               {:plan p
                                                :type (:type p)
                                                :index (:index p)
                                                :score (plan-score p)
                                                :chosen (= p chosen)
                                                :reason (plan-reason p)})))]
                         {:plan chosen
                          :type (:type chosen)
                          :index (:index chosen)
                          :score (plan-score chosen)
                          :reason (plan-reason chosen)
                          :residual-exprs (if (= :lookup (:type chosen))
                                            (vec (or (:exprs chosen) []))
                                            [])
                          :alternatives alts}))
        entries
        (into []
              (keep
                (fn [[i step]]
                  (when (and (vector? step)
                             (#{:where :where*} (first step)))
                    (let [scan-only? (= :where* (first step))
                          exprs (vec (rest step))
                          base (subvec steps 0 i)
                          chosen (chosen-entry base exprs scan-only?)
                          predicates (mapv
                                       (fn [expr]
                                         (let [p (chosen-entry base [expr] scan-only?)]
                                           (assoc p :expr expr)))
                                       exprs)]
                      (merge {:step i
                              :exprs exprs
                              :predicates predicates}
                             chosen)))))
              (map-indexed vector steps))
        step-info
        (mapv (fn [[i step]]
                (let [op (when (vector? step) (first step))
                      base (subvec steps 0 i)
                      shortcut (when (= :agg op)
                                 (let [[_ cols & aggs] step]
                                   (when-some [sc (count-shortcut-info graph base cols aggs)]
                                     (select-keys sc [:kind :table-key :index :index-type :cols :binding :prefix-exprs]))))
                      joins (when (and (or (= :join op) (= :left-join op)) (seq base))
                              (mapv (fn [[right clause]]
                                      {:right right
                                       :clause clause
                                       :left-index (explain-join-side graph base (keys clause))
                                       :right-index (explain-join-side graph (r/to-relvar right) (vals clause))})
                                    (partition-all 2 (rest step))))]
                  (cond-> {:step i :op op}
                    shortcut (assoc :shortcut shortcut)
                    (seq joins) (assoc :joins joins))))
              (map-indexed vector steps))
        top-shortcut (some :shortcut (rseq step-info))]
    {:query query
     :materialized (boolean (contains? (::materialized graph) query))
     :count-shortcut top-shortcut
     :where entries
     :steps step-info}))

(defn explain-str
  "Human-readable rendering of (explain db query)."
  [explained]
  (let [mat-lines (when (:materialized explained)
                    ["  (materialized: O(1) read)"])
        where-lines (for [{:keys [step exprs type index score residual-exprs]} (:where explained)]
                      (str "  step " step " "
                           (if (= type :lookup)
                             (str "lookup on " (pr-str index)
                                  (when (seq residual-exprs)
                                    (str " + filter " (pr-str residual-exprs))))
                             "scan")
                           " for " (pr-str exprs)
                           " (score " score ")"))
        sc (:count-shortcut explained)
        sc-lines (when sc
                   [(str "  count shortcut (" (name (:kind sc)) "): "
                         (case (:kind sc)
                           :table (str "table " (pr-str (:table-key sc)))
                           :group (str "buckets of " (pr-str (:index sc)))
                           :where (str "bucket lookup on " (pr-str (:index sc)))))])
        join-lines (for [{:keys [step op joins]} (:steps explained)
                         :when (seq joins)
                         {:keys [left-index right-index]} joins]
                     (str "  step " step " " (name op)
                          " left=" (if (:reused left-index) "reuse " "build ") (pr-str (:index left-index))
                          " right=" (if (:reused right-index) "reuse " "build ") (pr-str (:index right-index))))
        body (concat mat-lines where-lines sc-lines join-lines)]
    (str/join
      "\n"
      (cons (str "query: " (pr-str (:query explained)))
            (if (seq body) body ["  (no where clauses)"])))))

(defn- hash-index-range-iterable
  "clojure.core/subseq but works on hashmaps, yeah yeah its linear, but if you
  have a map of k to n rows then it can still be faster to scan keys than all rows."
  [m test v]
  (eduction
    (filter (fn [entry] (test (key entry) v)))
    m))

(defn compile-plan [graph plan]
  (case (:type plan)
    nil (:relvar plan)
    :scan (conj (:relvar plan) (into [:where*] (:exprs plan)))
    :lookup
    (let [{:keys [index, key, exprs]} plan
          [itype & iexprs] (r/head index)
          row-expr-idx (into {} (map-indexed (fn [i x] [x i])) iexprs)
          u (= :unique itype)
          df {:xf (mapcat (fn [x] (vals x)))}
          dfe (if u
                {:xf (comp (:xf df) (mapcat index-leaf-rows))}
                {:xf (comp (:xf df) cat)})
          v (vec (repeat (count iexprs) df))
          v (assoc v (dec (count iexprs)) dfe)


          ;; compile :key to walks
          walks
          (reduce-kv
            (fn [v test m]
              (reduce-kv
                (fn [v row-expr const-exprs]
                  (let [i (row-expr-idx row-expr)
                        lst (= i (dec (count iexprs)))
                        nxt (if lst
                              (if u
                                index-leaf-rows
                                identity)
                              #(some-> % vector))
                        card (count const-exprs)
                        st (fn [test core-test]
                            ;; subseq picks its direction by identity with
                            ;; clojure.core's > and >=, and applies the test to
                            ;; the map comparator's result against 0, so a btree
                            ;; walk takes the core function: given the engine's
                            ;; own >= it scanned from the start and stopped at the
                            ;; first key below the bound, returning nothing
                            (let [subseq-fn (if (= :btree itype)
                                                #(subseq %1 core-test %3)
                                                hash-index-range-iterable)
                                    e (first const-exprs)
                                    vxf (mapcat (comp nxt val))]
                                ;; jolt rejects a set literal built from two
                                ;; identical values (the JVM reader dedupes
                                ;; them), so compare by identity instead
                                (if (or (identical? df (v i)) (identical? dfe (v i)))
                                  {:xf (mapcat (fn [m] (eduction vxf (subseq-fn m test e))))}
                                 (update
                                   (v i)
                                   :post
                                   (fnil conj [])
                                   [test row-expr e]))))]
                    (->>
                      (case test
                        := (case card
                             1 (let [e (first const-exprs)]
                                 {:xf (mapcat (fn [m] (nxt (m e))))})
                             {:xf (mapcat (fn [m] (eduction (mapcat (comp nxt m)) const-exprs)))})
                        :< (case card
                             1 (st e/< <))
                        :> (case card
                             1 (st e/> >))
                        :>= (case card
                              1 (st e/>= >=))
                        :<= (case card
                              1 (st e/<= <=)))
                      (assoc v i))))
                v
                m))
            v
            key)
          xf (apply comp (map :xf walks))
          post-exprs (mapcat :post walks)
          exprs (concat exprs post-exprs)
          id (get-id graph index)
          provide [[provide (fn [db] (let [{:keys [mem]} (db id)]
                                       (when-some [idx mem]
                                         (eduction xf [idx]))))]]]
      (if (seq exprs)
        (conj provide (into [:where*] exprs))
        provide))))

(defn optimise-where
  [graph relvar exprs]
  (let [plans (where-plans graph relvar exprs)
        plan (choose-plan plans)]
    (compile-plan graph plan)))

;; ---------------------------------------------------------------------------
;; index-backed count shortcuts
;;
;; Count-only aggregates are answered from maintained state: the table set for
;; an unfiltered whole-table count, index buckets for a grouped count on a
;; matching maintained index, or the chosen lookup bucket for an equality
;; filtered count. The shortcut node is stateless: provides read the current
;; table/index state, and materialized nodes read deltas (and the updated
;; index/table) to emit old/new count rows. The normal group/row-count path is
;; used whenever the shape is not exactly a count shortcut.

(defn- count-no-arg? [expr]
  (let [count-fns #{count 'count `count}]
    (or (contains? count-fns expr)
        (and (vector? expr)
             (= 1 (count expr))
             (contains? count-fns (first expr))))))

(defn- count-only-binding [aggs]
  (when (= 1 (count aggs))
    (let [agg (first aggs)]
      (when (and (vector? agg) (= 2 (count agg)))
        (let [[binding expr] agg]
          (when (and (keyword? binding) (count-no-arg? expr))
            binding))))))

(defn- table-key-of-relvar [relvar]
  (when (and (vector? relvar) (= 1 (count relvar)))
    (let [step (first relvar)
          op (when (vector? step) (first step))]
      (case op
        :from (let [t (second step)]
                (cond
                  (keyword? t) t
                  (and (vector? t) (not (retain-step? t))) (table-key-of-relvar t)
                  :else nil))
        :table (second step)
        nil))))

(defn- count-row [cols ks binding n]
  (let [m (reduce (fn [m [k v]] (assoc m k v)) {} (map vector cols ks))]
    (assoc m binding n)))

(defn- leaf-size [v unique?]
  (cond
    (nil? v) 0
    unique? (count (index-leaf-rows v))
    :else (count v)))

(defn- bucket-rows-count [v depth unique?]
  (cond
    (nil? v) 0
    (zero? depth) (leaf-size v unique?)
    :else (reduce (fn [^long acc sub]
                    (+ acc (bucket-rows-count sub (dec depth) unique?)))
                  0
                  (vals v))))

(defn- index-group-entries [m depth unique?]
  (cond
    (nil? m) []
    (= 1 depth)
    (into []
          (keep (fn [[k v]]
                  (let [n (leaf-size v unique?)]
                    (when (pos? n) [[k] n]))))
          m)
    :else
    (into []
          (mapcat (fn [[k sub]]
                    (map (fn [[ks n]] [(into [k] ks) n])
                         (index-group-entries sub (dec depth) unique?))))
          m)))

(defn- find-count-group-index [graph base cols]
  (let [indexes (find-indexes graph base)
        matching (filter
                   (fn [idx]
                     (let [[itype & exprs] (r/head idx)]
                       (and (#{:hash :btree :unique} itype)
                            (= (vec cols) (vec exprs))
                            (some? (get-node graph idx)))))
                   indexes)
        rank (fn [idx] (case (r/head-operator idx) :unique 0 :hash 1 :btree 2 3))]
    (first (sort-by rank matching))))

(defn- where-count-shape [left]
  (when (and (vector? left) (>= (count left) 2))
    (let [step (peek left)
          base (subvec left 0 (dec (count left)))]
      (when (and (vector? step) (= :where (first step)))
        (let [exprs (vec (rest step))]
          (when (seq exprs)
            {:base base
             :exprs exprs}))))))

(defn- count-shortcut-info [graph left cols aggs]
  (when-some [binding (count-only-binding aggs)]
    (let [cols (vec (distinct cols))
          table-key (table-key-of-relvar left)
          wshape (where-count-shape left)]
      (when-not (contains? (set cols) binding)
        (cond
          (and (empty? cols) table-key)
          {:kind :table
           :table-key table-key
           :cols []
           :binding binding}

          (and (empty? cols) wshape)
          (let [base (:base wshape)
                plans (where-plans graph base (:exprs wshape))
                plan (choose-plan plans)
                idx (:index plan)
                idx-head (when idx (r/head idx))
                [itype & iexprs] idx-head
                key (:key plan)
                eqm (when (and (map? key) (= #{:=} (set (keys key)))) (get key :=))
                k (when (map? eqm) (count eqm))
                prefix-exprs (when (and k (pos? k) (<= k (count iexprs)))
                               (vec (take k iexprs)))
                plan-ok? (and (= :lookup (:type plan))
                              (empty? (:exprs plan))
                              idx
                              (#{:hash :btree :unique} itype)
                              (some? (get-node graph idx))
                              (seq prefix-exprs)
                              ;; For materialized shortcuts, require table-backed
                              ;; base so upstream deltas are exact set diffs.
                              (or *no-mat* (some? (table-key-of-relvar base)))
                              (every? (fn [expr]
                                        (let [vs (get eqm expr)]
                                          (and (set? vs) (= 1 (count vs)))))
                                      prefix-exprs))]
            (when plan-ok?
              {:kind :where
               :base base
               :index idx
               :index-id (get-id graph idx)
               :index-type itype
               :index-exprs (vec iexprs)
               :prefix-exprs prefix-exprs
               :prefix-vals (mapv #(first (get eqm %)) prefix-exprs)
               :cols []
               :binding binding}))

          (seq cols)
          (when table-key
            (when-some [idx (find-count-group-index graph left cols)]
              (let [[itype & iexprs] (r/head idx)]
                {:kind :group
                 :base left
                 :index idx
                 :index-id (get-id graph idx)
                 :index-type itype
                 :index-exprs (vec iexprs)
                 :cols cols
                 :binding binding})))

          :else nil)))))

(defn- count-shortcut-node [graph info]
  (let [{:keys [kind index index-id index-type index-exprs cols binding
                table-key prefix-exprs prefix-vals]} info
        unique? (= :unique index-type)
        depth (count index-exprs)
        rem-depth (- depth (count prefix-vals))
        mem-of (fn [db] (when index-id (get-in db [index-id :mem])))
        where-count-in (fn [mem]
                         (if (nil? mem)
                           0
                           (let [sub (if (= 1 (count prefix-vals))
                                       (get mem (first prefix-vals))
                                       (get-in mem prefix-vals))]
                             (bucket-rows-count sub rem-depth unique?))))]
    (if *no-mat*
      ;; cold query: a pure provide node reading the maintained table/index
      (let [provide-fn
            (case kind
              :table
              (fn [db]
                [(count-row [] [] binding (count (get db table-key)))])

              :group
              (fn [db]
                (let [mem (mem-of db)]
                  (if (nil? mem)
                    []
                    (mapv (fn [[ks n]] (count-row cols ks binding n))
                          (index-group-entries mem depth unique?)))))

              :where
              (fn [db]
                [(count-row [] [] binding (where-count-in (mem-of db)))]))]
        {:deps []
         :provide provide-fn})
      ;; materialized query: depend on the table/index node and emit old/new
      ;; count rows from deltas, with provide for initialization
      (case kind
        :table
        (let [dep (if table-key [[:from table-key]] (first (:base info)))]
          {:deps [dep]
           :generation true
           :provide (fn [db]
                      [(count-row [] [] binding (count (get db table-key)))])
           :flow (flow dep
                       (fn [db inserted deleted forward]
                         (let [new-count (count (get db table-key))
                               old-count (- (+ new-count (count (or deleted [])))
                                            (count (or inserted [])))]
                           (if (= new-count old-count)
                             db
                             (forward db
                                      [(count-row [] [] binding new-count)]
                                      [(count-row [] [] binding old-count)])))))})

        :group
        (let [col-fns (mapv e/row-fn cols)
              group-key (fn [row] (mapv #(% row) col-fns))]
          {:deps [index]
           :generation true
           :provide (fn [db]
                      (let [mem (mem-of db)]
                        (if (nil? mem)
                          []
                          (mapv (fn [[ks n]] (count-row cols ks binding n))
                                (index-group-entries mem depth unique?)))))
           :flow (flow index
                       (fn [db inserted deleted forward]
                         (let [ins (or inserted [])
                               dels (or deleted [])
                               group-counts (fn [rows]
                                              (reduce (fn [m row]
                                                        (let [k (group-key row)]
                                                          (update m k (fnil inc 0))))
                                                      {} rows))
                               ic (group-counts ins)
                               dc (group-counts dels)
                               ks (distinct (concat (keys ic) (keys dc)))
                               mem (mem-of db)
                               old-rows (u/mutable-list)
                               new-rows (u/mutable-list)]
                           (reduce
                             (fn [_ k]
                               (let [ins-n (get ic k 0)
                                     del-n (get dc k 0)
                                     leaf (when (some? mem) (get-in mem k))
                                     new-n (leaf-size leaf unique?)
                                     old-n (- (+ new-n del-n) ins-n)]
                                 (when (not= old-n new-n)
                                   (when (pos? old-n)
                                     (u/add-to-mutable-list old-rows
                                                            (count-row cols k binding old-n)))
                                   (when (pos? new-n)
                                     (u/add-to-mutable-list new-rows
                                                            (count-row cols k binding new-n))))))
                             nil ks)
                           (let [nrs (u/iterable-mut-list new-rows)
                                 ors (u/iterable-mut-list old-rows)]
                             (if (and (empty? nrs) (empty? ors))
                               db
                               (forward db nrs ors))))))})

        :where
        (let [pfns (mapv e/row-fn prefix-exprs)
              matches? (if (= 1 (count pfns))
                         (let [f (first pfns) v (first prefix-vals)]
                           (fn [row] (= v (f row))))
                         (fn [row]
                           (loop [i 0]
                             (if (= i (count pfns))
                               true
                               (if (= (nth prefix-vals i) ((nth pfns i) row))
                                 (recur (inc i))
                                 false)))))]
          {:deps [index]
           :generation true
           :provide (fn [db]
                      [(count-row [] [] binding (where-count-in (mem-of db)))])
           :flow (flow index
                       (fn [db inserted deleted forward]
                         (let [ins (reduce (fn [^long n r] (if (matches? r) (inc n) n)) 0 (or inserted []))
                               dels (reduce (fn [^long n r] (if (matches? r) (inc n) n)) 0 (or deleted []))
                               new-n (where-count-in (mem-of db))
                               old-n (- (+ new-n dels) ins)]
                           (if (= new-n old-n)
                             db
                             (forward db
                                      [(count-row [] [] binding new-n)]
                                      [(count-row [] [] binding old-n)])))))})))))

(defn- try-count-shortcut [graph left cols aggs]
  (when-some [info (count-shortcut-info graph left cols aggs)]
    (count-shortcut-node graph info)))

(defn- setop [left head n]
  (let [[_ & relvars] head]
    (cond
      (seq left)
      (reduce (fn [left r] (conj (require-set left) [n (require-set (r/to-relvar r))])) left relvars)
      (empty? relvars) [[:const]]
      :else
      (let [left (r/to-relvar (first relvars))
            relvars (rest relvars)]
        (if (seq relvars)
          (reduce (fn [left r] (conj (require-set left) [n (require-set (r/to-relvar r))])) left relvars)
          [[:from left]])))))

(defn to-dataflow* [graph relvar self]
  (let [relvar (r/to-relvar relvar)
        left (r/left relvar)
        head (r/head relvar)
        operator (r/operator head)]
    (if (fn? operator)
      (let [[op & args] head] (apply op graph self left args))
      (case operator
        :from
        (let [[_ relvar] head
              relvar (if (keyword? relvar)
                       [[:table relvar]]
                       relvar)]
          (conj relvar [pass]))

        :where
        (let [[_ & exprs] head]
          (if *no-mat*
            (optimise-where graph left exprs)
            (add-implicit-joins #(conj left [where (where-pred exprs)]))))

        :where*
        (let [[_ & exprs] head]
          (add-implicit-joins #(conj left [where (where-pred exprs)])))

        :without
        (let [[_ & cols] head]
          (conj left [transform (without-fn cols)]))

        :retain
        (let [[_ cols] head]
          (conj left [transform (retain-fn cols)]))

        :without-unsafe
        (let [[_ & cols] head]
          (conj left [transform-unsafe (without-fn cols)]))

        :join-as-coll
        (let [[_ right clause binding {:keys [unsafe]}] head
              right (r/to-relvar right)]
          (add-implicit-joins
            (fn []
              (let [[left seekl] (find-join-index graph left (keys clause) (vals clause))
                    [right seekr] (find-join-index graph right (vals clause) (keys clause))]
                (conj left
                      [join-coll seekl right seekr]
                      [(if unsafe transform-unsafe transform)
                       (fn [{:keys [left coll]}]
                         (assoc left binding coll))])))))

        :join
        (let [[_ & joins] head]
          (reduce (fn [left [right clause]]
                    (add-join left (r/to-relvar right) clause graph)) left (partition-all 2 joins)))

        :left-join
        (let [[_ & joins] head]
          (reduce (fn [left [right clause]] (add-left-join left (r/to-relvar right) clause graph)) left (partition-all 2 joins)))

        :extend
        (let [[_ & extends] head]
          (add-implicit-joins #(conj left [transform (extend-fn extends)])))

        :extend-unsafe
        (let [[_ & extends] head]
          (add-implicit-joins #(conj left [transform-unsafe (extend-fn extends)])))

        :expand
        (let [[_ & expansions] head]
          (add-implicit-joins #(conj left [expand (expand-fn expansions)]) [transform join-merge]))

        :select
        (let [[_ & selections] head
              left (relvar-or-dual left)
              extensions (filterv vector? selections)
              deps (selection-deps selections)
              project (project-fn deps)]
          (if (seq extensions)
            (conj left (into [:extend] extensions) [transform project])
            (conj left [transform project])))

        :select-unsafe
        (let [[_ & selections] head
              left (relvar-or-dual left)
              extensions (filterv vector? selections)
              deps (selection-deps selections)
              project (project-fn deps)]
          (if (seq extensions)
            (add-implicit-joins #(conj left [transform-unsafe (comp project (extend-fn extensions))]))
            (conj left [transform-unsafe project])))

        :set
        (let [[_] head]
          (conj left [save-set]))

        :hash
        (let [[_ & exprs] head]
          (add-implicit-joins #(conj left [save-hash (mapv e/row-fn exprs)])))

        :btree
        (let [[_ & exprs] head]
          (add-implicit-joins #(conj left [save-btree (mapv e/row-fn exprs)])))

        :check
        (let [[_ & checks] head
              left (require-set left)]
          (add-implicit-joins #(conj left [runf (check-fn left checks) identity])))

        :req
        (let [[_ & cols] head]
          (conj left (into [:check] (map #(req-col-check left %)) cols)))

        :fk
        (let [[_ right clause opts] head]
          (add-implicit-joins
            (fn []
              (let [references (r/to-relvar right)
                    origin left
                    _ (when (and (:cascade opts) (not (r/unwrap-table origin)))
                        (u/raise "Cascading :fk constraints are only allowed on tables" {:relvar origin, :references references, :clause clause}))
                    [left seekl] (find-join-index graph left (keys clause) (vals clause))
                    [right seekr] (find-join-index graph references (vals clause) (keys clause))]
                (conj left [fk seekl right seekr clause origin references opts])))))

        :unique
        (let [[_ & exprs] head]
          (add-implicit-joins #(conj left [save-unique (mapv e/row-fn exprs) exprs])))

        :constrain
        (let [[_ & constraints] head
              each (mapv #(conj left %) constraints)]
          {:deps each
           :flow (apply flow (for [e each
                                   kv [e flow-pass]]
                               kv))})

        :const
        (let [[_ coll] head]
          [[provide (constantly coll)]])

        :intersection (setop left head intersection)

        :union (setop left head union)

        :difference (setop left head difference)

        :table
        (let [[_ table-key] head]
          {:deps []
           :table table-key
           :flow {nil flow-pass}
           :provide (fn [db] (db table-key))})

        :agg
        (let [[_ cols & aggs] head]
          (if-some [node (try-count-shortcut graph left cols aggs)]
            node
            (conj left [agg cols aggs])))

        :qualify
        (let [[_ namespace] head]
          (conj left [transform #(reduce-kv (fn [m k v] (assoc m (keyword namespace (name k)) v)) {} %)]))

        :rename
        (let [[_ renames] head]
          (conj left [transform #(set/rename-keys % renames)]))

        :lookup
        (let [[_ index & path] head]
          [[lookup index path]])

        :sort
        (let [[_ & sorts] head
              [btree view-fn] (find-sort-btree graph left sorts)]
          (conj btree [save-view view-fn]))

        :sort-limit
        (let [[_ n & sorts] head
              [btree view-fn] (find-sort-btree graph left sorts)]
          (conj btree [save-limited-view (comp #(take n %) view-fn)]))

        (u/raise "Unknown dataflow operator, check for typos.")))))

(defn to-dataflow [graph relvar]
  (let [ret (to-dataflow* graph relvar relvar)]
    ((fn ! [ret]
       (if (vector? ret)
         (! (to-dataflow* graph ret relvar))
         ret)) ret)))

(defn dependencies
  "Returns the (table name) dependencies of the relvar, e.g what tables it could be affected by."
  [relvar]
  (binding [*idn* 0
            *ids* {}]
    ((fn rf [s relvar]
       (if (empty? relvar)
         s
         (if-some [table (r/unwrap-table-key relvar)]
           (conj s table)
           (let [head (r/head relvar)
                 op (r/operator head)]
             (case op
               :from (let [[_ i] head] (rf s i))
               :lookup (let [[_ i] head] (rf s i))
               (let [{:keys [deps]} (to-dataflow {} relvar)]
                 (reduce rf s deps)))))))
     #{} relvar)))

(defn- tag-generation [graph node-id generation]
  (let [{e-gen :generation
         :keys [provide
                deps]
         :as node} (graph node-id)]
    (if (and provide e-gen)
      graph
      (let [graph (assoc graph node-id (assoc node :generation generation))]
        (reduce #(tag-generation %1 (id %2) generation) graph deps)))))

(defn- depend [graph dep dependent]
  (let [{:keys [dependents]
         :or {dependents #{}}
         :as node} (graph dep)
        dependents (conj dependents dependent)
        node (assoc node :dependents dependents)
        graph (assoc graph dep node)]
    graph))

(defn- undepend [graph dep dependent]
  (let [{:keys [dependents]
         :or {dependents #{}}
         :as node} (graph dep)
        dependents (disj dependents dependent)
        node (assoc node :dependents dependents)]
    (assoc graph dep node)))

(defn- unlink [graph table-key]
  (let [tables (::tables graph {})
        id (tables table-key)]
    (if id
      (update graph id dissoc :linked)
      graph)))

(defn- enumerate-used-tables
  [graph nid]
  ((fn rf [s nid]
     (let [node (graph nid)
           table (:table node)
           deps (:deps node)]
       (if table
         (conj s table)
         (transduce (map #(get-id graph %)) (completing rf) s deps))))
   #{} nid))

(defn- add-to-graph* [graph relvar]
  (cond
    (empty? relvar) graph
    (contains? graph (*ids* relvar)) graph
    :else
    (let [nid (id relvar)
          pruned (if (and (not *no-mat*)
                          (= relvar *prune-target*)
                          (not (retain-anywhere? relvar)))
                   (prune-relvar graph relvar retain-all)
                   relvar)
          {:keys [deps table] :as node}
          (if (= pruned relvar)
            (to-dataflow graph relvar)
            ;; keep the user's relvar as the graph node (so watch/mat/q keep
            ;; referring to it) and let it pass through the pruned pipeline
            {:deps [pruned]
             :flow (flow pruned flow-pass)})
          graph (assoc graph nid (assoc node :relvar relvar))
          graph (if table (update graph ::tables assoc table nid) graph)
          graph (reduce add-to-graph* graph deps)
          graph (reduce #(depend %1 (id %2) nid) graph deps)
          graph (tag-generation graph nid (::generation graph 0))
          graph (reduce unlink graph (enumerate-used-tables graph nid))]
      graph)))

(defn add-to-graph [graph relvar]
  (binding [*ids* (::ids graph {})
            *idn* (::idn graph 0)]
    (let [graph (add-to-graph* graph relvar)
          graph (assoc graph ::ids *ids* ::idn (inc *idn*))]
      graph)))

(defn del-from-graph* [graph relvar]
  (cond
    (= [] relvar) graph
    (contains? (::materialized graph) relvar) graph
    (contains? (::watched graph) (get-id graph relvar)) graph
    (not (contains? graph (get-id graph relvar))) graph
    :else
    (let [{:keys [dependents
                  deps
                  table]} (graph (get-id graph relvar))]
      (if (seq dependents)
        graph
        (let [nid (id relvar)
              graph (reduce unlink graph (enumerate-used-tables graph nid))
              graph (dissoc graph nid)
              graph (if table (update graph ::tables dissoc table) graph)
              graph (reduce #(undepend %1 (id %2) nid) graph deps)
              graph (reduce del-from-graph* graph deps)
              _ (set! *ids* (dissoc *ids* relvar))]
          graph)))))

(defn del-from-graph [graph relvar]
  (binding [*ids* (::ids graph {})
            *idn* (::idn graph 0)]
    (let [graph (del-from-graph* graph relvar)
          graph (assoc graph ::ids *ids* ::idn *idn*)]
      graph)))

(defn inc-generation [graph]
  (assoc graph ::generation (inc (::generation graph 0))))

(def ^:private ^:dynamic *tracking* nil)

(defn- track [id added deleted]
  (when (and *tracking* (*tracking* id))
    (let [ntracking (update *tracking* id (fn [{:keys [adds dels]}]
                                            {:adds (reduce u/add-to-mutable-list (or adds (u/mutable-list)) added)
                                             :dels (reduce u/add-to-mutable-list (or dels (u/mutable-list)) deleted)}))]
      (set! *tracking* ntracking)))
  nil)

(def ^:private ^:dynamic *work* nil)

(defn- record-work! [id inserted deleted]
  (when-some [w *work*]
    (let [n-in (long (if (nil? inserted) 0 (count inserted)))
          n-del (long (if (nil? deleted) 0 (count deleted)))]
      (vswap! w update id
              (fn [m]
                (let [{:keys [added deleted calls] :or {added 0 deleted 0 calls 0}} m]
                  {:added (+ added n-in)
                   :deleted (+ deleted n-del)
                   :calls (inc calls)}))))))

(defn- tracked-flow [id f]
  (fn tracking-flow [db inserted deleted]
    (let [[inserted deleted] (normalize-delta inserted deleted)]
      (if (and (nil? inserted) (nil? deleted))
        db
        (do
          (record-work! id inserted deleted)
          (track id inserted deleted)
          (f db inserted deleted))))))

(defn link
  [graph table-key]
  (letfn [(build-fn [graph edge id]
            (let [{:keys [dependents
                          flow]} (graph id)
                  flow-fn (get flow edge flow-noop)
                  forward-fn (case (count dependents)
                               0 flow-noop
                               1 (build-fn graph id (first dependents))
                               (let [fns (mapv #(build-fn graph id %) dependents)]
                                 (fn flow-fan-out [db inserted deleted]
                                   (let [inserted (u/realise-coll inserted)
                                         deleted (u/realise-coll deleted)]
                                     (reduce
                                       (fn flow-step [db f]
                                         (f db inserted deleted))
                                       db
                                       fns)))))
                  forward (tracked-flow id forward-fn)
                  linked (fn flow [db inserted deleted] (flow-fn db inserted deleted forward))]
              linked))]
    (if-some [table-id (-> graph ::tables (get table-key))]
      (update graph table-id assoc :linked (build-fn graph nil table-id))
      graph)))

;; d1, d2* d3
;;  |  |   |
;; c1, c2  |
;; _|__|___|
;; b1
;; |
;; a1 provide

;; a1,b1,c1,d1 have generation 0
;; add d2 to graph with generation 1
;; we need to recur remove the generation on deps until we hit a :provide node

(defn init [graph relvar]
  (let [new-generation (::generation graph)
        provided (volatile! #{})]
    (letfn [(id [relvar] (get-id graph relvar))
            (forward-fn [graph dep dependents]
              (normalize-forward
                (case (count dependents)
                  0 flow-noop
                  1 (get (:init (graph (first dependents))) dep)
                  (let [fns (mapv (comp #(get % dep) :init graph) dependents)]
                    (fn flow-fan-out [db inserted deleted]
                      (let [inserted (u/realise-coll inserted)
                            deleted (u/realise-coll deleted)]
                        (reduce
                          (fn flow-step [db f] (f db inserted deleted))
                          db
                          fns)))))))
            (dirty? [graph id]
              (let [generation (:generation (graph id))]
                (cond
                  (= new-generation generation) true
                  generation false
                  :else true)))
            (dirty [graph id]
              (let [{:keys [dependents]} (graph id)]
                (filterv #(dirty? graph %) dependents)))
            (link-uninitialised [graph uninit]
              (let [{:keys [deps
                            flow]
                     :as node} (graph uninit)
                    dirty (dirty graph uninit)
                    graph (reduce link-uninitialised graph dirty)
                    forward (forward-fn graph uninit dirty)
                    init (reduce
                           (fn [m edge]
                             (let [dep (id edge)
                                   flow-fn (get flow dep flow-noop)]
                               (assoc m dep (fn init [db inserted deleted]
                                              (flow-fn db inserted deleted forward)))))
                           {}
                           deps)]
                (assoc graph uninit (assoc node :init init :init-forward forward))))
            (init [graph relvar]
              (let [{:keys [deps
                            generation
                            provide
                            results]} (graph (id relvar))

                    already-fired (contains? @provided (id relvar))

                    rs (when-not already-fired
                         (or results
                             (when (and provide
                                        (or (not= generation new-generation)
                                            (empty? deps)))
                               (provide graph))))]

                (cond
                  already-fired graph

                  rs
                  (let [graph (link-uninitialised graph (id relvar))
                        f (:init-forward (graph (id relvar)))]
                    (vswap! provided conj (id relvar))
                    (f graph rs nil))

                  :else
                  (reduce init graph deps))))]
      (init graph relvar))))

(extend-protocol w/GraphUnsafe
  Object
  (set-graph [m graph]
    (when-not (map? m)
      (u/raise "Only maps are usable as relatum databases"))
    (w/->Database m graph))
  (get-graph [_] {}))

(defn gg [db] (w/get-graph db))
(defn- sg [db graph] (w/set-graph db graph))

(defn- mat [graph self left is-query]
  (let [left-id (id left)]
    {:deps [left]
     :flow (flow left (fn [db inserted deleted _]
                        (let [node (db left-id)
                              s (:results node)
                              rs (:result-set node)]
                          (if s
                            (if (and (delta-empty? inserted) (delta-empty? deleted))
                              db
                              (let [old-set @rs
                                    dels (when (seq deleted)
                                           (into [] (filter #(contains? old-set %)) deleted))
                                    adds (when (seq inserted)
                                           (into [] (remove #(contains? old-set %)) inserted))]
                                (if (and (empty? dels) (empty? adds))
                                  db
                                  (let [t (transient old-set)
                                        t (if (seq dels) (reduce disj! t dels) t)
                                        t (if (seq adds) (reduce conj! t adds) t)
                                        ns (persistent! t)]
                                    (update db left-id assoc
                                            :results ns
                                            :result-set (delay ns))))))
                            (let [inserted (if is-query inserted (u/realise-coll inserted))]
                              (update db left-id assoc
                                      :results inserted,
                                      :result-set (delay (set inserted))))))))
     :provide (fn [db] (some-> (db left-id) :result-set deref))}))

(declare transact)

(defn- create-graph-if-missing
  ([db]
   (cond
     (empty? db) db
     (w/db? db) db
     :else (transact (w/set-graph db {}) [db])))
  ([db q]
   (cond
     (empty? db) db
     (w/db? db) db
     :else
     (let [deps (dependencies q)]
       (transact (w/set-graph db {}) [(select-keys db deps)])))))

(defn materialize
  ([db relvar] (materialize db relvar {}))
  ([db relvar opts]
   (cond
     (keyword? relvar) db
     (contains? (::materialized (gg db)) relvar) db
     :else
     (binding [*no-mat* (:query opts false)
               *prune-target* relvar]
       (let [db (create-graph-if-missing db)
             graph (gg db)
             graph (inc-generation graph)
             matrelvar (conj relvar [mat (:query opts false)])
             graph (add-to-graph graph matrelvar)
             graph (if (:ephemeral opts) graph (update graph ::materialized u/set-conj relvar))
             graph (init graph matrelvar)
             graph (if (:query opts)
                     graph
                     (if-some [nid (get-id graph relvar)]
                       (let [node (get graph nid)]
                         (if (or (contains? node :results) (contains? node :view))
                           graph
                           (assoc graph nid (assoc node :results #{} :result-set (delay #{})))))
                       graph))]
         (sg db graph))))))

(defn dematerialize [db relvar]
  (cond
    (keyword? relvar) db
    :else
    (let [db (create-graph-if-missing db)
          graph (gg db)
          graph (update graph ::materialized disj relvar)
          nid (get-id graph relvar)
          graph (if nid (update graph nid dissoc :results :result-set) graph)
          mat-relvar (conj relvar [mat false])
          graph (del-from-graph graph mat-relvar)]
      (sg db graph))))

(defn qraw
  "A version of query who's return type is undefined, just some seqable/reducable collection of rows."
  [db query]
  (if (keyword? query)
    (query db)
    (or
      (let [graph (gg db)]
        (when-some [node (graph (get-id graph query))]
          (or (:view node)
              (:results node))))
      (let [db (create-graph-if-missing db query)
            db (materialize db query {:query true})
            graph (gg db)]
        (when-some [node (graph (get-id graph query))]
          (or (:view node)
              (:results node)))))))

(defn q
  [db query]
  (seq (qraw db query)))

(defn- net-table-change
  "Returns [new-set net-inserts net-deletes]. Relations are sets, so the net
  change is simply the difference between the new and old sets: a row deleted
  and reinserted unchanged cancels."
  [data inserts deletes]
  (let [old-set (cond
                  (nil? data) #{}
                  (set? data) data
                  :else (set data))
        ins (when inserts
              (if (vector? inserts) inserts (vec inserts)))
        dels (when deletes
               (if (vector? deletes) deletes (vec deletes)))
        drows (when dels
                (into [] (filter old-set) dels))
        after-del (if (seq drows) (reduce disj old-set drows) old-set)
        new-set (if ins (into after-del ins) after-del)
        net-adds (if ins
                   (into [] (comp (filter #(not (contains? old-set %)))
                                  (filter #(contains? new-set %))
                                  (distinct))
                         ins)
                   [])
        net-dels (if (seq drows)
                   (into [] (comp (filter #(not (contains? new-set %)))
                                  (distinct))
                         drows)
                   [])]
    [new-set net-adds net-dels]))

(def ^:private ^:dynamic *tx-touched* nil)

(defn- record-table-delta! [table-key nrows drows]
  (when *tx-touched*
    (vswap! *tx-touched* update table-key
            (fn [cur]
              (let [{:keys [added deleted] :or {added #{} deleted #{}}} cur
                    [added deleted]
                    (reduce (fn [[a d] row]
                              (if (contains? a row)
                                [(disj a row) d]
                                [a (conj d row)]))
                            [added deleted]
                            drows)
                    [added deleted]
                    (reduce (fn [[a d] row]
                              (if (contains? d row)
                                [a (disj d row)]
                                [(conj a row) d]))
                            [added deleted]
                            nrows)]
                {:added added :deleted deleted})))))

(defn change-table [db table-key inserts deletes]
  (let [graph (gg db)
        table-id (-> graph ::tables (get table-key))
        {:keys [linked
                relvar]} (when table-id (graph table-id))
        [ndata nrows drows] (net-table-change (graph table-key) inserts deletes)]
    (cond
      (and (empty? nrows) (empty? drows)
           (contains? graph table-key))
      db

      linked
      (let [graph (assoc graph table-key ndata)
            db (assoc db table-key ndata)
            graph (linked graph nrows drows)]
        (record-table-delta! table-key nrows drows)
        (sg db graph))

      relvar
      (let [graph (link graph table-key)]
        (change-table (sg db graph) table-key inserts deletes))

      :else
      (let [graph (assoc graph table-key ndata)
            db (assoc db table-key ndata)]
        (record-table-delta! table-key nrows drows)
        (sg db graph)))))

(defn watch [db relvar]
  (let [relvar (r/to-relvar relvar)
        db (materialize db relvar {:ephemeral true})
        graph (gg db)
        id (get-id graph relvar)
        graph (update graph ::watched u/set-conj id)]
    (sg db graph)))

(defn unwatch [db relvar]
  (let [relvar (r/to-relvar relvar)
        graph (gg db)
        graph (update graph ::watched disj (get-id graph relvar))
        db (sg db graph)
        db (if (contains? (::materialized graph) relvar)
             db
             (dematerialize db relvar))]
    db))

(defn- to-table-key [k-or-relvar]
  (if (keyword? k-or-relvar)
    k-or-relvar
    (r/unwrap-table-key k-or-relvar)))

(defn- delete-where [db table-key exprs]
  (let [rows (q db (conj [[:table table-key]] (into [:where] exprs)))]
    (if (seq rows)
      (change-table db table-key nil rows)
      db)))

(defn- update-f-or-set-map-to-fn [f-or-set-map]
  (if (map? f-or-set-map)
    (reduce-kv (fn [f k e] (comp f (let [f2 (e/row-fn e)] #(assoc % k (f2 %))))) identity f-or-set-map)
    f-or-set-map))

(defn- update-where [db table-key f-or-set-map exprs]
  (let [rows (q db (conj [[:table table-key]] (into [:where] exprs)))
        f (update-f-or-set-map-to-fn f-or-set-map)
        new-rows (eduction (map f) rows)]
    (if (seq rows)
      (change-table db table-key new-rows rows)
      db)))

(defn materialized? [db relvar]
  (contains? (::materialized (gg db)) relvar))

(defn index [db relvar]
  (case (r/head-operator relvar)
    (:hash :btree :unique :set)
    (let [graph (gg db)
          id (get-id graph relvar)
          {:keys [mem]} (graph id)]
      mem)
    nil))

(defn transact-error [tx]
  (u/raise "Unrecognized transact form" {:tx tx}))

(defn- upsert-base [db table-key f rows]
  (let [unique-indexes (find-indexes (gg db) unique? table-key)

        path-fns
        (reduce
          (fn [m unique]
            (let [[_ & exprs] (r/head unique)
                  path (if (seq exprs) (apply juxt (map e/row-fn exprs)) (constantly [nil]))]
              (assoc m unique path)))
          {}
          unique-indexes)

        drop-self (volatile! #{})
        drop-old (volatile! #{})
        replacement (volatile! {})

        _ (run!
            (fn [unique]
              (let [path (path-fns unique)
                    idx (index db unique)
                    m2 {}
                    seek #(get-in idx %)]
                (reduce
                  (fn [m2 row]
                    (let [pth (path row)
                          self-collision (m2 pth)
                          old-raw (seek pth)
                          old-rows (index-leaf-rows old-raw)
                          old-row (first old-rows)
                          new-row (if old-row (f old-row row) row)]
                      (when (and self-collision (not= self-collision row))
                        (vswap! drop-self conj self-collision))
                      (when (seq old-rows)
                        (vswap! drop-old into old-rows))
                      (when-not (identical? row new-row)
                        (vswap! replacement assoc row new-row))
                      (assoc m2 pth row)))
                  m2
                  rows)))
            unique-indexes)

        add-rows (eduction (comp (remove @drop-self) (distinct) (map #(@replacement % %))) rows)
        del-rows @drop-old

        db (change-table db table-key add-rows del-rows)]
    db))

(defn- insert-or-replace [db table-key rows]
  (upsert-base db table-key (fn [_ new] new) rows))

(defn- insert-or-update [db table-key f rows]
  (let [f (update-f-or-set-map-to-fn f)]
    (upsert-base db table-key (fn [old _] (f old)) rows)))

(defn- insert-or-merge [db table-key binding rows]
  (upsert-base db table-key (bind-fn binding) rows))

(defn- insert-ignore [db table-key rows]
  ;; we can tune this further, but this works.
  (insert-or-update db table-key identity rows))

(defn- transact* [db tx]
  (cond
    (map? tx) (reduce-kv (fn [db table rows] (change-table db (to-table-key table) rows nil)) db tx)
    (seq? tx) (reduce transact* db tx)
    (nil? tx) db
    (fn? tx) (transact* db (tx db))
    :else
    (let [[op table & args] tx
          table-key (to-table-key table)]
      (case op
        :insert (change-table db table-key args nil)
        :delete-exact (change-table db table-key nil args)
        :delete (delete-where db table-key args)
        :update (let [[f-or-set-map & exprs] args] (update-where db table-key f-or-set-map exprs))
        :insert-or-replace (insert-or-replace db table-key args)
        :insert-or-update (let [[f-or-set-map & rows] args] (insert-or-update db table-key f-or-set-map rows))
        :insert-or-merge (let [[binding & rows] args] (insert-or-merge db table-key binding rows))
        :insert-ignore (insert-ignore db table-key args)
        :replace-all (change-table db table-key args (q db table-key))
        (transact-error tx)))))

(defn- cascade [db]
  (let [cascade-tx (reduce-kv (fn [acc [table2 _references _clause] rows]
                                (conj acc (into [:delete-exact table2] rows)))
                              [] *foreign-key-cascades*)
        _ (set! *foreign-key-cascades* {})
        db (reduce transact* db cascade-tx)]
    (if (seq *foreign-key-cascades*)
      (cascade db)
      db)))

(defn- db-map [db]
  (if (w/db? db) (w/unwrap db) db))

(defn- validate-unique! [db]
  (let [graph (gg db)]
    (doseq [[_ {:keys [node-id relvar exprs old-row new-row path]}] *unique-violations*]
      (let [cur (get-in graph (into [node-id :mem] path))
            rows (seq (index-leaf-rows cur))]
        (when (> (count rows) 1)
          (let [rowset (set rows)
                o (if (and old-row (contains? rowset old-row)) old-row (first rows))
                n (if (and new-row (contains? rowset new-row) (not= new-row o))
                    new-row
                    (first (remove #(= % o) rows)))]
            (u/raise (ukey-error relvar exprs)
                     {:relatum.engine/error :unique-key-violation
                      :relvar relvar
                      :old-row o
                      :new-row n})))))))

(defn transact [db tx-coll]
  (binding [*foreign-key-cascades* {}
            *foreign-key-violations* {}
            *check-violations* {}
            *unique-violations* {}
            *tx-touched* (volatile! {})]
    (let [db0 db
          db (create-graph-if-missing db)
          db (reduce transact* db tx-coll)
          db (cascade db)]

      (doseq [[[relvar references clause] rows] *foreign-key-violations*]
        (when (seq rows)
          (u/raise "Foreign key violation" {:relatum.engine/error :foreign-key-violation
                                            :relvar relvar, :references references, :clause clause, :rows rows})))

      (doseq [[[relvar check] rows] *check-violations*
              :let [graph (gg db)
                    id (get-id graph relvar)
                    idx (if-some [tk (r/unwrap-table-key relvar)]
                          (graph tk #{})
                          (:mem (graph id) #{}))
                    rows (seq (filter idx rows))]]
        (when-some [row (first rows)]
          (let [error (e/row-fn (:error check "Check violation"))]
            (u/raise (error row) {:relatum.engine/error :check-violation
                                  :relvar relvar, :check check, :rows rows}))))

      (validate-unique! db)

      (let [orig-map (db-map db0)
            db0-db? (w/db? db0)
            graph-ok? (or (not db0-db?)
                          (let [g (gg db0)]
                            (every? (fn [[k v]] (identical? (get g k) v)) orig-map)))
            touched @*tx-touched*
            changed? (or (not graph-ok?)
                         (boolean
                           (some (fn [[k {:keys [added deleted]}]]
                                   (or (seq added)
                                       (seq deleted)
                                       (not (contains? orig-map k))))
                                 touched)))]
        (if changed? db db0)))))

(defn- to-table-key-if-table [relvar]
  (if (r/table-relvar? relvar) (to-table-key relvar) relvar))

(defn- work-stage [relvar]
  (let [op (when relvar (r/head-operator relvar))]
    (cond
      (keyword? op) op
      (fn? op) :node
      :else :other)))

(defn- work-report [work graph]
  (let [entries (mapv
                  (fn [[id stats]]
                    (let [rv (:relvar (get graph id))
                          k (if (some? rv) (to-table-key-if-table rv) id)
                          op (work-stage rv)]
                      [k op stats]))
                  @work)
        add-stats (fn [a b]
                    {:added (+ (:added a 0) (:added b 0))
                     :deleted (+ (:deleted a 0) (:deleted b 0))
                     :calls (+ (:calls a 0) (:calls b 0))})
        stages (reduce (fn [m [_k op stats]]
                         (update m op (fn [cur] (add-stats (or cur {:added 0 :deleted 0 :calls 0}) stats))))
                       {}
                       entries)
        nodes (reduce (fn [m [k _op stats]]
                        (update m k (fn [cur]
                                      (if (some? cur)
                                        (add-stats cur stats)
                                        stats))))
                      {}
                      entries)
        total (reduce (fn [acc [_ _ stats]] (add-stats acc stats))
                      {:added 0 :deleted 0 :calls 0}
                      entries)]
    {:nodes nodes
     :stages stages
     :total total}))

(defn track-transact
  "Like transact, but instead of returning you a database, returns a map of

    :db the result of (apply transact db tx)
    :changes a map of {relvar {:added [row1, row2 ...], :deleted [row1, row2, ..]}, ..}

  opts may carry {:work true}; then the result also has

    :work {:nodes {node-key {:added n :deleted n :calls n}, ...}
           :stages {operator {:added n :deleted n :calls n}, ...}
           :total {:added n :deleted n :calls n}}

  Counting is skipped entirely unless opted in. The :changes allow you to react
  to additions/removals from derived relvars, and build reactive systems."
  ([db tx-coll] (track-transact db tx-coll nil))
  ([db tx-coll opts]
   (binding [*tracking* (zipmap (::watched (gg db)) (repeat #{}))
             *work* (when (:work opts) (volatile! {}))]
     (let [db (create-graph-if-missing db)
           ost db
           ograph (gg ost)
           db (transact db tx-coll)
           graph (gg db)
           [graph changes]
           (reduce
             (fn [[g ch] [id {:keys [adds dels]}]]
               (let [{:keys [result-set relvar] :or {result-set (delay #{})}} (g id)
                     onode (ograph id)
                     {oresults :result-set :or {oresults (delay #{})}} onode
                     added (filterv (every-pred @result-set (complement @oresults))
                                    (distinct (u/iterable-mut-list adds)))
                     deleted (filterv (every-pred (complement @result-set) @oresults)
                                      (distinct (u/iterable-mut-list dels)))
                     ;; Preserve result-set object identity across multi-command
                     ;; transactions whose net effect on this watched view is empty.
                     g (if (and (empty? added) (empty? deleted)
                                (some? (:results onode))
                                (some? (:result-set onode))
                                (not (identical? (:result-set onode) result-set)))
                         (update g id assoc
                                 :results (:results onode)
                                 :result-set (:result-set onode))
                         g)]
                 [g (assoc ch (to-table-key-if-table relvar)
                           {:added added :deleted deleted})]))
             [graph {}]
             *tracking*)
           db (if (identical? graph (gg db)) db (sg db graph))
           result {:db db
                   :changes changes}]
       (if (:work opts)
         (assoc result :work (work-report *work* graph))
         result)))))
