# The full transformation grammar

**Status:** In progress; step 1 of `0.0.0-alpha.3`. Selectors, missing join and
grouping keys, order, ordered windows and slices are in a stack of draft pull
requests from [59](https://github.com/VisruthSK/rupam/pull/59) up; see
[Handoff](#handoff). Build the rest on top of that stack.

## Objective

Every verb, selector and table form in `docs/spec/tables.md` checks, lowers
to dplyr and Polars, and agrees with the reference evaluator. An analyst can
take a real dataset from raw file to tidy result without leaving Rupam. Every
conformance case on table verbs is active on every target.

Read first: `docs/spec/tables.md` (all of it), `docs/spec/missing.md`,
`docs/spec/stdlib.md` (Reductions, Transforms), `docs/spec/conformance.md`,
[pull request 12](https://github.com/VisruthSK/rupam/pull/12) (the smaller checker), `AGENTS.md`.

## Where it stands

- **Built:**
  - `mutate`, `filter`, `select`, `rename`, `arrange`, `slice_head`,
    `summarize`, `count` and `distinct`;
  - the six joins with keys, cardinality and coverage;
  - basic `pivot_longer` and `pivot_wider`.
- **Missing**, with the cases each step activates:

| Step | Grammar | Cases |
|---|---|---|
| 1. Order | ordered windows: `lag` and `lead` with `order_by`, cumulative sums, `row_number`, rank; `slice_min` and `slice_max` with tie semantics; order witnesses carried through `filter` and projections | `lag-over-tied-rows`, `lag-ordered-within-groups`, `order-survives-filter-and-select`, `slice-drops-ties-inside`, `lag-within-entry-groups` |
| 2. Selectors | `across` with `starts_with`, `where(is_number)` and others: static expansion, collisions rejected, zero matches a no-op, the grouping column excluded | `across-with-selector`, `across-within-groups` |
| 3. Reshaping | `pivot_wider` with duplicate cells and `values_fn`, enum-derived levels, discovered levels committed by lock; `pivot_longer` with numeric promotion | `duplicate-pivot-cell`, `pivot-levels-from-enum`, `pivot-longer-promotes-values`, `discovered-pivot-levels` |
| 4. Combining | `bind_rows` by name with missing cells; `expand` and `complete` over observed, enum and range domains, with `fill` | `bind-different-columns`, `complete-fills-absent-rows`, `expand-over-enum-levels` |
| 5. Tables as values | `Table([...])` literals; `lookup` on a key returning an optional row; helpers over table parameters that keep column order | `table-from-records`, `lookup-by-key`, `table-annotation-column-order` |
| 6. Validation | `validate` counts and thresholds (experimental) | `validation-fractions` |

## Handoff

Done in the stack: `across`, row order as a proof or a check on the data,
`lag`, `lead` and `row_number` with `order_by =`, `slice_min` and `slice_max`
with ties, and `by =` on every slice.

Left: `rank`, `cumsum` and `cummean`; steps 3 to 6 of the table above; and the
property generator, which does not produce `across`, windows or the new slices.

Decided by the author:

- A join or grouping key that can be missing needs a policy, and
  `missing = error` stops in the same way for both.
- Order the checker cannot prove is accepted and checked on the data. Ties are
  `unordered-slice`. Target programs carry no check.
- `across` rejects a column name it would create twice.
- Generated R orders text by its bytes. Everything else assumes an en-US
  locale until 0.6.0.

Ready to use for `bind_rows`: `dplyr::bind_rows`,
`tidypolars::bind_rows_polars` and `pl.concat(how = "diagonal_relaxed")` all
fill absent columns and widen `Int` to `Float`, as `tables.md` asks. The
checker computes the schema and rejects other differences in type. A
`Bind_rows of table list` source beside `Join` in `TransformIR` is enough, and
the result has no key and no order. This was sketched and never built.

Behavior of tidypolars 0.20 that lowering must avoid:

- `lag(order_by = desc(x))` ignores `desc`, and puts missing keys first.
  Prepared `.order_*` columns replace the sort key.
- `min_rank(desc(x))` is wrong for text. A second `min_rank` over the negated
  first one works, but ranks are unsigned, so convert with `as.integer` before
  negating.
- `value - lag(value, order_by = x)` is wrong inside groups. An ordered window
  inside an expression is computed in a `.window*` column of its own first.

A step that only checks data (`Assert_total`, `Assert_present`,
`Assert_cutoff`) must be dropped in `Dialect.table` when the code is not for a
session, or it reaches target programs.

## Design rules

- **One checker.** A verb is declared once in `lib/verb.ml` and is a typed
  rule in `lib/verbs.ml` that elaborates
  to Typed Core, the language's definition; `Lower` then maps it to
  TransformIR. It uses the solver's shapes, presence and requirements:
  missing policy, group scope and the new order requirement. No verb has its
  own inference.
- **Order is a requirement, like a missing policy.** A positional operation
  (`lag`, `slice_min`, `first`) demands a total order within its group. An
  `arrange` on a key, a `by =` group and a unique column discharge it. The
  order witness survives `filter` and projections
  (`order-survives-filter-and-select`). The smaller checker already plans
  `Order` as a requirement kind, so this step completes it.
- **The order witness also serves the conformance runner.** Today a table
  records only the sort columns still visible, so after `arrange(a, b)`
  drops `b` it reads as sorted by `a` with ties, though the spec keeps the
  whole sequence. The runner therefore compares every sorted result
  exactly. Once the witness records the full sort key, compare sorted
  results with ties as ordered tie blocks, as `docs/spec/conformance.md`
  asks, and add a case with genuine ties.
- **Static schemas.** `across` and pivots expand statically from schemas,
  enums or locked levels. Levels discovered at run time are provisional
  until a lock commits them (`discovered-pivot-levels`).
- **Native lowering.** Each verb lowers to the idiomatic dplyr or Polars
  form: `dplyr::lag` and `pl.col().shift().over()`, `tidyr::complete` and a
  cross join plus a left join, `bind_rows` and `pl.concat(how =
  "diagonal")`. Where the libraries differ, Rupam's semantics win: ties,
  missing keys and stable order are written out, never left to a default.
- **Windows and lazy results.** A windowed verb is not row-wise, so it
  publishes whole (`lib/windowed.ml`), unless the stack's index views land
  first.

## Order of work

Do the steps in the table's order; each is its own pull request, green on every
target. Order comes first because `slice_min`, windows and `complete`'s fill
all depend on it. Selectors come next because the reshaping steps use them.

## Done

- Every case in the table is active and passes on the reference evaluator,
  dplyr and Polars, and no active case regresses.
- The differential generator (`test/differential`) produces programs with
  every new verb and agrees with the reference evaluator.
- These [acceptance analyses](../roadmap.md) run end to end:
  - the time series: `lag`, cumulative sums, gaps filled with `complete`;
  - reshaping wide to long and back.
- `scripts/dev check`, the native Windows suite and CI are green.
