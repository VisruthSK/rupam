# The full transformation grammar

**Status:** Not started; step 1 of `0.0.0-alpha.3`, after alpha.2's smaller
checker and verb table. Build it on `main`
after pull request 9 (helpers) and the smaller checker land, so new verbs use
one solver and one requirement mechanism.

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
| 1. Order | ordered windows: `lag` and `lead` with `order_by`, cumulative sums, `row_number`, rank; `slice_min` and `slice_max` with tie semantics; order witnesses carried through `filter` and projections | C71, C72, C73, C108, C121 |
| 2. Selectors | `across` with `starts_with`, `where(is_number)` and others: static expansion, collisions rejected, zero matches a no-op, the grouping column excluded | C77, C106 |
| 3. Reshaping | `pivot_wider` with duplicate cells and `values_fn`, enum-derived levels, discovered levels committed by lock; `pivot_longer` with numeric promotion | C74, C75, C76, C115 |
| 4. Combining | `bind_rows` by name with missing cells; `expand` and `complete` over observed, enum and range domains, with `fill` | C78, C80, C81 |
| 5. Tables as values | `Table([...])` literals; `lookup` on a key returning an optional row; helpers over table parameters that keep column order | C79, C126, C137 |
| 6. Validation | `validate` counts and thresholds (experimental) | C109 |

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
  order witness survives `filter` and projections (C73). The smaller checker
  already plans `Order` as a requirement kind, so this step completes it.
- **The order witness also serves the conformance runner.** Today a table
  records only the sort columns still visible, so after `arrange(a, b)`
  drops `b` it reads as sorted by `a` with ties, though the spec keeps the
  whole sequence. The runner therefore compares every sorted result
  exactly. Once the witness records the full sort key, compare sorted
  results with ties as ordered tie blocks, as `docs/spec/conformance.md`
  asks, and add a case with genuine ties.
- **Static schemas.** `across` and pivots expand at check time from schemas,
  enums or locked levels. Levels discovered at run time are provisional
  until a lock commits them (C115).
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
