# relatum

A relational store for jolt: relic's query engine ported, plus a declarative
schema layer where you describe tables in SQL-ish DDL and the library enforces
the shape of the data (types, required columns, uniques, foreign keys, cascade
deletes).

```clojure
(require '[relatum.schema :as s] '[relatum.core :as rc])

(s/create-table :person
  [[:id      :int  :primary :key]
   [:name    "varchar(64)" :required]
   [:balance :real :default 0.0]])

(def db (-> (rc/create-db)
            (rc/insert :person {:id 1 :name "Ada" :balance 100.0})
            (rc/insert :person {:id 2 :name "Grace" :balance 500.0})
            (rc/insert :person {:id 3 :name "Linus"})))
```

A row that breaks its declaration (a string where an `:int` belongs, an
over-long name, a missing required column) is rejected before the engine sees
it, with ex-data saying which column and why. `s/create-table*` does the same
at runtime for schemas loaded from data.

## Querying

A query is a vector of operations over the database, and `rc/q` returns the
matching rows:

```clojure
(set (rc/rows db :person))
;; => #{{:id 1, :name "Ada", :balance 100.0}
;;     {:id 2, :name "Grace", :balance 500.0}
;;     {:id 3, :name "Linus", :balance 0.0}}

(rc/q db [[:from :person] [:where [= :name "Ada"]]])
;; => ({:id 1, :name "Ada", :balance 100.0})

;; operations pipeline left to right: filter, then keep the named columns
(set (rc/q db [[:from :person]
               [:where [> :balance 50]]
               [:select :name]]))
;; => #{{:name "Ada"} {:name "Grace"}}
```

Rows come back in no particular order because a relation is a set.
Expressions compose (`[:and ...]`, `[:or ...]`, `[:not ...]`) and comparisons
chain like their Clojure counterparts, with the column first: `[<= :balance
100]` asks `balance <= 100`. Two constants chain, so `[<= :balance 100 500]`
means `balance <= 100 <= 500`. To keep rows inside an interval, spell it
`[:and [>= :balance 100] [<= :balance 500]]`.

```clojure
;; [:agg [group-cols] bindings] groups rows; group by nothing for a whole-table total
(rc/q db [[:from :person] [:agg [] [:n count]]])
;; => ({:n 3})

;; inspect access paths, index lookups, and count shortcuts without materializing
(rc/explain-str db [[:from :person] [:where [= :id 1]]])
```

Joins, the remaining aggregates (`rel/sum`, `rel/avg`, ...), sorting,
plan inspection (`rc/explain`), and sub-selects are the same query language
with `relatum.engine` aliased. [docs/queries.md](docs/queries.md) covers them.

## Nested access

When the access path is known up front, read the database like a nested map
instead of querying: every declared table's primary key, unique columns, and
foreign keys maintain a nested map under a derived name, kept current by each
transaction:

```clojure
(get-in (rc/index db :person/by-id) [1])
;; => {:id 1, :name "Ada", :balance 100.0}
```

Composites are declared (`(s/create-index :order [:cust-id :status])` gives
you `:order/by-cust-id+status`), and every hop of a read is a map lookup, so
there is no table scan and no plan to consult. A read is strict: an index the db
does not keep throws rather than silently rebuilding it, so declare indexes
before `create-db` or install them with `rc/ensure-index`. Details in
[docs/queries.md](docs/queries.md).

## Graphs

Any table (or query result) whose rows carry two related columns becomes a
graph: pass the table name or a full query to `graph-of`, or edge maps
directly to `graph`. Non-integer node values (keywords, uuids, strings) are
dictionary-encoded to dense ids in first-seen order, and everything comes back
decoded. Integers pass through as ids, so they must be nonnegative. An edge
missing an endpoint, or carrying a negative integer endpoint, throws ex-info
with `:relatum/error` `:missing-endpoint` or `:negative-node`.

```clojure
(require '[relatum.graph :as g])

(s/create-table :follows
  [[:src :text]
   [:dst :text]])

(def db (-> (rc/create-db)
            (rc/insert :follows {:src "alice" :dst "bob"})
            (rc/insert :follows {:src "bob" :dst "carol"})
            (rc/insert :follows {:src "carol" :dst "alice"})))

(def follow-graph (g/graph-of db :follows))

(g/neighbors follow-graph "alice")   ;; => (["bob" 1.0])
(g/degree follow-graph "alice")      ;; => 1
(g/in-degree follow-graph "carol")   ;; => 1
```

Traversal and analysis return rows keyed by `:node`, so results can be
transacted straight back into the database:

```clojure
(set (g/bfs follow-graph "alice"))
;; => #{{:node "alice", :distance 0} {:node "bob", :distance 1}
;;     {:node "carol", :distance 2}}

(g/shortest-path follow-graph "alice" "carol")
;; => {:path ["alice" "bob" "carol"], :distance 2.0}
```

`dfs` gives preorder visitation indices, `dijkstra` weighted distances, and
`pagerank`/`connected-components` rank each node and label the undirected
components. An edge with a `:weight` (a finite, nonnegative number) makes the
graph weighted; edges without one default to weight 1.0.

```clojure
(def weighted (g/graph [{:src :a :dst :b :weight 1.0}
                        {:src :b :dst :c :weight 1.0}
                        {:src :a :dst :c :weight 5.0}]))

(g/shortest-path weighted :a :c)
;; => {:path [:a :b :c], :distance 2.0}

(g/pagerank weighted :iters 30)
;; => ({:node :a, :rank ...} ...)

(g/connected-components weighted)
;; => ({:node :a, :component :a} {:node :b, :component :a} {:node :c, :component :a})
```

Layout is sorted CSR (compressed sparse row) in flat long arrays with
lazy reverse adjacency: builds are O(V+E), `has-edge?` runs O(log deg)
binary search, and `bfs`, `dfs`, `dijkstra`, `shortest-path`, `pagerank`,
`connected-components`, `topsort`, `louvain`, `clustering-coefficient`,
`betweenness`, `closeness`, `mst`, and LFTJ `triangle-count`/`triangles`
all execute in `jolt.native` regions. See [docs/graphs.md](docs/graphs.md).

## Columnar analytics

For analytical scans, aggregations, group-bys, Top-K, or large equi-joins over
immutable Relatum tables, `relatum.columnar` provides an opt-in cached columnar
mirror compiled through `jolt.native`:

```clojure
(require '[relatum.columnar :as col])

(def ct (col/columnize db :person {:sort-by :id}))

;; O(N/1024) whole-table aggregates via 1024-row chunk zone maps
(col/aggregate ct {:n [:count] :total [:sum :balance] :mx [:max :balance]})

;; three-tier morsel filters, dense/composite group-by, chunk-pruned Top-K, HLL
(col/filter ct [:and [> :balance 50.0] [not= :name "Linus"]])
(col/top-k ct 2 :balance :desc)
(col/count-distinct-approx ct :name)
```

`columnize` caches mirrors by the immutable table-set's identity (`identical?`),
so repeated reads hit in O(1) and any transaction invalidates the cache
automatically. All core kernels are AOT `native`/`defnative` regions (compatible
with both MIR JIT and static `jolt build`); compound numeric arithmetic filters
also JIT-fuse via shape-cached `native-fn` when `(jolt.native/jit?)` is true.
See [docs/columnar.md](docs/columnar.md).

## Performance

`bench/bench.clj` measures the engine against plain maps, vectors and sets at
10,000 rows (`jolt bench/bench.clj` to run it). The guidance those numbers
support:

- Materialize the queries you run repeatedly. `rel/mat` installs a query's
  dataflow into the database; after that a read doesn't re-plan, and every
  write updates the result incrementally. Materialized pipelines prune unread
  columns ahead of joins, filters and extensions, cancel net-zero deltas so
  unchanged materialized results keep their object identity, and answer
  whole-table, indexed-group, and prefix-equality `count` aggregates directly
  from maintained table sets and index buckets. You pay a little on each write
  and save the whole computation on each read. A materialized aggregate answers
  hundreds of times faster than reducing over the rows on every call, and a
  materialized join several times faster than rebuilding it with `map`.

  ```clojure
  (require '[relatum.engine :as rel])

  (def db (rel/mat db [[:from :person] [:agg [] [:total [rel/sum :balance]]]]))

  (rc/q db [[:from :person] [:agg [] [:total [rel/sum :balance]]]])
  ;; => ({:total 600.0})

  ;; the total follows the write: no re-plan, no re-computation of old rows
  (rc/q (rc/insert db :person {:id 4 :name "Alan" :balance 25.0})
        [[:from :person] [:agg [] [:total [rel/sum :balance]]]])
  ;; => ({:total 625.0})
  ```

- Inspect query plans and incremental work. `(rc/explain db query)` and
  `(rc/explain-str db query)` show whether `:where` clauses hit a maintained
  index or scan, whether an `:agg` uses a count shortcut, and which indexes a
  join reuses — without materializing anything. For watched queries,
  `(rel/track-transact db {:work true} tx...)` reports net deltas processed per
  dataflow node and stage.
- Don't put an unindexed cold query in a hot loop. Cold read-only queries run
  through an algebraic optimizer (`[:or [= :col v1] [= :col v2]]` rewrites to
  indexed `contains?`, predicates push below `:select`/`:extend`/`:without`/
  `:rename`/grouped `:agg`/`:join`, redundant `:sort` before `:agg` drops,
  total filters reorder by selectivity/cost), hoist `try/catch` out of per-row
  loops, build cold joins on the smaller side, use an O(N log K) bounded heap
  for `:sort-limit`, and read maintained indexes directly without cloning the
  dataflow graph. For "rows where this column is that value",
  `(rc/lookup db :order :cust-id 42)` reads the column's index directly with
  lowest overhead.
- Give point lookups an index. Through a materialized `[:unique ...]`, a cold
  query by id reads the index directly (roughly 25x faster than a linear
  vector scan at 10k rows); `rc/index` and `rc/lookup` avoid query dispatch
  entirely.
- Reach for `relatum.columnar` on bulk analytical workloads. Its cached typed
  columns, chunk zone maps, morsel filters, dense direct-index group-by,
  chunk-pruned Top-K, and native open-addressing hash join run orders of
  magnitude faster than row-map queries at 100k+ rows (`bench/columnar.clj`).
- `rc/insert` validates the row against the schema, roughly six times the
  cost of a bare engine insert. For bulk loads, `rc/insert-many` and
  `rc/insert-tables` (a map of table to rows) validate every row but write
  them in one transaction, within a small factor of a bare
  `rel/transact` with the same map. `bench/bulk.clj` measures both.

The costs sit where you would expect them: planning on cold reads, index
maintenance on writes.

## Updating and deleting

```clojure
(def db (rc/update db :person [= :id 3] assoc :balance 25.0))
(rc/row db :person 3)              ; the row by primary key
(def db (rc/delete db :person [= :id 3]))
(def db (rc/delete db :person))   ; every row of the table
```

`rc/update` takes a function of the old row (and any extra arguments for it)
and validates what it returns against the schema. The database is a value:
every write returns a new one, and a rejected write throws, leaving the old
database untouched.

## Computed columns

A column declared `:as expr` is derived from the rest of its row on every
insert and update, and stored, so it can be unique, checked and indexed:

```clojure
(s/create-table :line
  [[:id    :int  :primary :key]
   [:qty   :int]
   [:price :real]
   [:total :real :as [* :qty :price]]])

(-> (rc/create-db)
    (rc/insert :line {:id 1 :qty 3 :price 50.0})
    (rc/row :line 1))
;; => {:id 1, :qty 3, :price 50.0, :total 150.0}
```

Writing a computed column yourself rejects with `:generated-column`. See
[docs/tables.md](docs/tables.md#computed-columns).

## CSV

`relatum.csv` loads a table from CSV text, reading each cell by its column's
type, and exports a table or query back:

```clojure
(require '[relatum.csv :as csv])

(def db (csv/insert (rc/create-db) :person
                    "id,name,balance\n1,Ada,100\n2,Grace,\n"))

(csv/export db :person)
;; => "id,name,balance\n1,Ada,100.0\n2,Grace,0.0\n"
```

A blank cell takes the column's default, a bad cell rejects with the line it
came from, and the whole file goes in as one transaction. Structural CSV
scanning and `:int`/`:real`/`:bool` cell parsing run over raw `^bytes` in
`jolt.native` regions without per-cell String allocations. Details in
[docs/csv.md](docs/csv.md).

## Immutability

The database is a persistent value built on Clojure's ordinary immutable
structures. There is no global store of rows anywhere: the engine namespace
holds no state, and the dataflow graph a materialized query maintains rides
inside the database value itself.

Every write returns a new database and leaves every existing one alone, so
branching just works:

```clojure
(def db (rc/insert db :person {:id 4 :name "Alan" :balance 25.0}))
(def db2 (rc/insert db :person {:id 5 :name "Radia" :balance 900.0}))

(rc/q db [[:from :person] [:agg [] [:n count]]])
;; => ({:n 4})    ; the write that made db2 left db alone

(rc/q db2 [[:from :person] [:agg [] [:n count]]])
;; => ({:n 5})
```

Materialized views follow the same rule. They are part of the database value,
so two transactions branching from one materialized database each maintain
their own results, and the original keeps answering with what it had.

The only process-global state is the table registry. `s/create-table`
registers declarations in a process-wide atom, because a foreign key names a
table and something has to bind that name. That is metadata, not data. Rows
and query results only ever travel through the database value. `rc/create-db`
reads the registry once when it installs constraints. Registering another
table later changes an existing database not at all until you extend it with
`rc/table-constraints`.

Full API documentation, with verified examples, lives in [docs/](docs/):
tables, types, queries, writing data, CSV, graphs, columnar analytics,
constraints, and the architecture. Every example there is checked by
`jolt docs/verify.clj`.

## Running things

- `jolt -M:test` runs the fast suite. `jolt -M:test --all` adds the 10k-trial
  property tests, which take a long time.
- `jolt -M:specs` runs the writ specs over the pure namespaces, exiting
  non-zero if any report is not `:ok`.
- `jolt bench/bench.clj` runs the engine against plain data structures at 10k
  rows; `bench/bulk.clj`, `bench/graph.clj`, `bench/csv.clj`, and
  `bench/columnar.clj` benchmark bulk writes, native graphs, CSV parsing, and
  columnar analytics.

`:specs` is a spec gate, not a proof gate. writ currently proves
one law symbolically; the rest are property-checked against generated inputs,
and the runner prints the split along with a reminder that a tested law holds
for the inputs tried, not for all inputs.

## License

MIT. `src/relatum/engine/` is ported from relic (MIT, Dan Stone / wotbrew);
relic's notice is reproduced verbatim in `LICENSE`.
