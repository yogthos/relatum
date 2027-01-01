# Columnar analytics

`relatum.columnar` provides an opt-in columnar mirror over any Relatum table
for high-throughput analytical queries using `jolt.native` regions.

## Building and caching a mirror

```clojure
(require '[relatum.columnar :as col])

(def ct (col/columnize db :orders))
;; Optional clustering by a column maximizes chunk zone-map skipping:
(def ct-sorted (col/columnize db :orders {:sort-by :id}))
```

`columnize` caches mirrors by the immutable table-set's identity (`identical?`).
Repeated calls on the same `db` snapshot hit the cache in O(1); any transaction
producing a new table set invalidates the cached mirror automatically. When the
table is registered via `relatum.schema`, DDL types guide primitive array
selection (`:int` -> `^longs`, `:real` -> `^doubles`, `:bool` -> `^longs`,
`:keyword`/`:text`/`:varchar` -> dictionary-encoded `^longs`); schemaless
tables infer column types automatically.

## Morsel filters and aggregates

Every 1024-row chunk stores min/max/sum/count zone maps. `select-rows` produces
a three-tier morsel selection (`SEG-NONE` / `SEG-ALL` / `SEG-MIX`), skipping
entire chunks in O(1) when zone maps prove a chunk is empty or all-matching:

```clojure
(def sel (col/select-rows ct [:and [= :dept "eng"] [>= :qty 20]]))
(col/rows ct sel)                       ;; materialize matching row maps
(col/filter ct [> [* :price :qty] 250]) ;; JIT-fused native-fn when (jit?) is true

;; Whole-table numeric aggregates fold chunk zone maps in O(N/1024):
(col/aggregate ct {:n [:count] :total [:sum :qty] :mx [:max :price]})
(col/aggregate ct sel {:n [:count] :total [:sum :qty]})
```

## Dense group-by, Top-K, joins, and distinct counts

```clojure
;; Single-key & 2-key mixed-radix direct-index group-by (zero hashing)
(col/group-by ct [:dept] {:n [:count] :total [:sum :qty]})
(col/group-by ct [:dept :status] {:n [:count] :total [:sum :qty]})

;; Chunk-extremum-pruned bounded-heap Top-K
(col/top-k ct 10 :price :desc)
(col/top-k ct sel 10 :price :desc)

;; Open-addressing native hash join on :int or :dict columns
(col/hash-join ct-orders ct-custs :cust-id :cid)
(col/join-rows ct-orders ct-custs :cust-id :cid)

;; Exact count-distinct (bitset / 64-slot stack-cached hash) & HyperLogLog
(col/count-distinct ct :cust-id)
(col/count-distinct-approx ct :cust-id)
```

All core analytical kernels are AOT `native`/`defnative` regions that compile to
C in `jolt build` binaries and run under MIR JIT in `jolt run` / REPL. Compound
arithmetic expression fusion via `native-fn` is gated on `(jolt.native/jit?)`
and falls back cleanly in static binaries.
