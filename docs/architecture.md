# Architecture

relatum is two layers. `relatum.engine` and everything under
`src/relatum/engine/` is Dan Stone's relic, ported to jolt. The rest is the
schema layer written for this project, which turns SQL-ish DDL into the
engine's own constraint operations.

## The engine

`src/relatum/engine/` holds the port. It is close to a line-for-line
translation of relic's `impl/` namespaces, and relic's test suite came with
it, so `engine_test.clj` (110 tests) is the port's acceptance gate.

- `relatum.engine` — the public surface: `q`, `transact`, `mat`, `watch`,
  `explain`/`explain-str`, aggregates, helpers. Everything in
  [Queries](queries.md) and [Writing data](writing-data.md) bottoms out here.
- `relatum.engine.dataflow` — the incremental engine itself: graph
  construction, nodes, transaction application, net-delta cancellation,
  materialized column pruning (`:retain`), index-backed count shortcuts, cold
  batch aggregation, smaller-side cold hash joins, direct cold index lookups,
  O(N log K) bounded-heap `:sort-limit`, algebraic cold-query optimization
  (`:or`-of-equalities to `contains?`, predicate pushdown, exception-safe
  selectivity filter reordering), hoisted batch `try/catch`, deferred unique
  validation, and plan/work reporting.
- `relatum.engine.relvar` / `expr` / `util` / `agg_index` — relvar shape,
  expression compilation, shared helpers, aggregate index trees.
- `relatum.engine.db` — the `Database` deftype that carries the dataflow
  graph next to the plain map.

The engine stores plain maps and knows nothing about the registry or about
DDL. Rows keep their key order — declared-column order on insert, written
order through `:select` and `[:agg cols]` — because projections and group rows
are built from ordered key vectors, not sets. A database is a value, and
`strip-meta` turns it back into a plain map when you want one.

## The schema layer

Five namespaces, each with one job. The split is mechanism versus edge: the
decisions are pure functions returning verdict maps, and the edges turn
verdicts into exceptions or engine ops.

- `relatum.type` — the type vocabulary. `parse-type`, `validate`,
  `conforms?`. Pure, throw-free, law-checked by writ.
- `relatum.plan` — DDL planning. A declaration goes in, a validated table
  description and its constraint ops come out, both as verdict maps. It also
  derives the access indexes a declaration implies (primary key, uniques,
  foreign keys — unique wins where a column is both unique and a reference)
  and validates declared composites. Pure.
- `relatum.schema` — the edge around plan. The global table and index
  registries, the ex-info policy, the `create-table` macro, coercion call
  sites.
- `relatum.integrity` — foreign-key decisions as pure functions over plain
  rows: `has-parent?`, `fk-verdict`, `check`, `check-verdict`.
- `relatum.core` — the agent-facing insert path. `insert` coerces, pre-checks
  references (through the parent's pk index when the db keeps one), then
  transacts. Also serves nested access: `index` reads a named nested map
  strictly, `ensure-index` installs one declared after the db was built.
- `relatum.graph` — sorted-CSR graph algorithms over any two-column edge table
  or query (`bfs`, `dfs`, `dijkstra`, `shortest-path`, `has-edge?`, `pagerank`,
  `connected-components`, `topsort`, `louvain`, `clustering-coefficient`,
  `betweenness`, `closeness`, `mst`, LFTJ `triangle-count`/`triangles`),
  compiled via `jolt.native`.
- `relatum.csv` — RFC 4180 CSV parser and schema-directed typed row loader with
  `jolt.native` `^bytes` structural scanning and primitive numeric/bool parsing.
- `relatum.columnar` — opt-in cached columnar mirror over Relatum tables with
  primitive/dictionary columns, 1024-row chunk zone maps, three-tier morsel
  selection, AOT `defnative` analytical kernels (filters, aggregates, dense &
  mixed-radix composite group-by, chunk-pruned Top-K, open-addressing hash
  join, exact and HyperLogLog count-distinct), and `(jolt.native/jit?)`-gated
  `native-fn` expression fusion.
- `relatum.query` — a single-arity `rows`/`insert` over the engine. It exists
  because writ's `ann` rejects multi-arity fns and the engine's `q` and
  `transact` are variadic, so a signature could not be given to them
  directly.

## Verdicts

Pure functions in this codebase return `{:ok true :value ...}` or
`{:ok false :error keyword :message string, ...}` instead of throwing. The
edge namespaces decide what a rejection means: `relatum.schema/rejected`
turns one into ex-info with `:relatum/error` in the ex-data. This is what
lets writ prove the pure namespaces total. The engine raises its own
`:relatum.engine/error`; `relatum.core` adds `:relatum/error` to those on
the way out, so its callers read one key.

## Testing and specs

- `jolt -M:test` runs the fast suite. `--all` adds the slow property tests.
- `jolt -M:specs` runs the writ specs over the five pure namespaces, exiting
  non-zero unless every report is `:ok`. The runner prints which laws were
  proved symbolically and which are only property-checked, so the gate is
  honest about the difference.

## Where relic ends and relatum begins

The engine namespaces keep relic's structure and docstrings, including relic's
error keywords (`:relatum.engine/error`) and the op vocabulary. When behavior
differs from relic it is usually a jolt constraint, not a design choice. Two
worth knowing:

- Only `:real` carries a type hint, because jolt coerces `^double` but treats
  `^long` as a non-coercing contract.
- The engine is effectful and unspec'd on purpose; writ only checks pure
  code, so the spec boundary is drawn at the pure namespaces.

If you are debugging something in the engine, relic's upstream repository and
its README remain the deeper reference for the dataflow design.
