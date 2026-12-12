# Fix what the benchmark suite measured

**Status:** Not started. Branch from `main`; one pull request.

## Objective

Remove the four costs that the benchmark suite measured and that no other
brief or stack already addresses: checking that grows faster than the
program, column summaries that redo work, a second worker for every viewer,
and `rupam lock` evaluating a lazy chain once per binding. Each fix keeps
semantics, diagnostics and guarantees exactly as they are, and each one shows
its effect in `foil` and the work counts.

Read first: `docs/spec/performance.md` (Cost of an interaction),
`docs/spec/session.md`, `docs/spec/development.md` (Benchmarks),
`AGENTS.md`.

## Out of scope: stack 17

Two other measured costs belong to
[stack 17](https://github.com/VisruthSK/rupam/stack/17) (pull requests 5, 14
and 15), which waits for the [safe-Rust native layer](native-safety.md).
Do not work around them here:

- **check-wide is almost all DuckDB.** The CLI takes about 16 s; checking the
  same program in process with stubbed inputs takes 63 ms. The difference is
  `Data_file.columns` scanning all 1,024 columns of the CSV. Talon's readers
  replace DuckDB.
- **Binding a table materializes it.** Binding `trips` writes all 3M rows to
  Arrow to report the row count, and showing `trips` afterwards writes it
  again under a different cache key (`Session.declare` and `Session.result`).
  [Rows on demand](https://github.com/VisruthSK/rupam/blob/lazy/docs/briefs/lazy-execution.md)
  replaces both paths.

When stack 17 merges, rerun `check-wide`, `first-result-*` and
`rupam-dev work` and record whether these two costs are gone.

## Method

1. Measure first: `foil` for time (`scripts/dev bench`), `rupam-dev work`
   for exact counts and `rupam-dev measure` for allocations per stage. For
   the checker, also profile a native build (`perf` under WSL, or
   `memtrace` for allocations) on the generated wide and long programs from
   `rupam-dev programs`.
2. One fix per commit. Each commit message gives its before and after numbers
   from that commit, from `foil` against the commit before it.
3. Keep a change only if `foil` shows it is faster or the counts show less
   work, with no regression elsewhere in the suite.

The numbers below come from one Windows laptop. They show the shape of each
problem, not targets.

## 1. Checking grows faster than the program

Checking takes 6.7 ms at 256 columns and 63 ms at 1,024 (`check width` in
`rupam-dev measure`), and grows with chained bindings at a fitted exponent
of about 1.4 (`check bindings`). It should be close to linear in both.

Likely causes, to confirm by profiling before changing anything:

- Schemas are association lists. `mutate` appends with
  `t.schema @ [ name, … ]` and tests `List.mem_assoc name t.schema` for each
  new column (`lib/verbs.ml`), which is quadratic in width. Column lookups
  in `lib/infer.ml` (`List.assoc n known`) are linear per reference.
- Every verb appends a stage with `t.stages @ [ … ]` (`Verbs.add`), which is
  quadratic in pipeline depth.
- `Scope.lookup` is `List.assoc_opt name env.names`, which is linear in the
  number of bindings for every name reference.

Column order is part of the semantics. Any replacement keeps the order it
has now: for example, an ordered list alongside a map from name to position,
behind an abstract type in `Types` or `Scope`. Keep the change inside the
module that owns the representation, so `TransformIR` and the backends see
the same values as today.

**Done when** `check width` and `check bindings` grow at an exponent near 1
in `rupam-dev measure`, `stage-check-width`, `stage-check-bindings` and
`check-long` are faster in `foil`, and the expect and property suites pass
unchanged.

## 2. Column summaries redo work

Summarizing the 18 supported columns of `trips` opens the Arrow file 18
times and makes 42 passes over the columns (`summarize every column` in
`rupam-dev work`).

- `Session.column_summary` opens a fresh handle for every column, because
  the console runs it in a background command while paging uses
  `r.arrow`, and the decoder in `arrow_stubs.c` is mutable. That handle can
  be opened once per result instead, owned by the result, used only by
  summaries (the console already runs one summary at a time), and closed
  in `discard`.
- An `Int` column runs `summary` and then `frequencies`: two passes plus a
  radix sort. Compute both from one pass where the kernels allow it.
- Results are immutable, so cache each column's summary on the result.
  Asking for the same column again does no work.

**Done when** `summarize every column` opens the file once and makes at most
one pass per column, the second request for a column makes none,
`stage-results` is faster in `foil`, and summary values match today's on
the taxi data and the existing tests.

## 3. A second worker for every viewer

`Session.open_draft` copies the session with `host = None`, so the viewer's
first sort or filter starts a new worker and re-establishes every binding in
it (`sort in the viewer`: 1 worker started, 3 requests, including reading
`trips` again). After a cancelled preview, `reset_cancelled_draft` closes
that worker and the next preview starts another. `viewer-sort` takes about
3 s, most of it start-up and reloading.

Drafts run in their own worker so that cancelling one can kill it without
touching the session's committed state. Keep that isolation. The options are:

- **Start the draft worker when the viewer opens**, in the background, and
  re-establish the bindings there before the first sort, so the first sort
  pays only its own query. After a cancellation, start the replacement in
  the background at once.
- **Keep one spare warm worker per session** with the bindings established,
  hand it to the next draft and replace it in the background. This is faster
  for the first sort, but it costs a second R or Python process for the
  whole session.

Recommendation: the first. It removes the wait without holding an idle
process when no viewer is open. **Ask the author before building either.**

**Done when** `viewer-sort` is faster in `foil`, the work counts show no
worker started on the path to the sorted page, and the console's
cancellation tests still pass.

## 4. `rupam lock` evaluates each lazy chain once per binding

`Session.verify` runs every definition, then materializes each table binding
on its own (`materialize h { table with source = Bound id; stages = [] }`).
On r-tidypolars a binding is a lazy frame, so collecting binding k
re-evaluates bindings 1 to k: quadratic over a chain. On the generated
256-binding program with 2-row input, the R worker grew past 2.4 GB. That is
why the `compile` benchmark uses the 16-binding program. This breaks the
rule in `docs/spec/performance.md` that each binding is evaluated once per
valid revision. Each materialization also writes an Arrow file only to
delete it.

`verify` exists so that every binding runs on the target before it is
locked. It must keep that guarantee: verifying only the last binding is not
enough, because projection and predicate pushdown can skip work that an
earlier binding would fail on. The options are:

- **Evaluate every binding in one plan**: Polars `collect_all` with common
  subplan elimination on Python and R polars, sharing each chain once.
  dplyr is eager, so each binding is already computed once there.
- **Collect each binding once, in dependency order**, and build later
  bindings on the collected frames. This is simple and linear, but it holds
  every intermediate in memory and changes the plan that Polars optimizes.

Either way, verification counts rows or checks the frame without writing
Arrow files. **Ask the author which option** keeps verification sound before
building it. Find the cause of the 2.4 GB in the same profile: memory that
grows over a 2-row input points to the size of the plan, not the data.

**Done when** locking the 256-binding program on r-tidypolars is linear in
time and memory, the `compile` benchmark moves to that program, and the lock
tests and conformance cases about verification pass unchanged.

## Verification

`scripts/dev check` passes, the Windows-native suite passes before push, and
CI passes on every release platform. Report the `foil` comparison and the
work counts for each fix in the pull request, as `docs/spec/development.md`
describes. New behaviour, such as summary caching and the background draft
worker, gets expect or integration tests.

## Constraints

- No speed may come from skipping a check, caching against an inexact key or
  weakening a guarantee.
- No mutable global state: caches belong to a result or a session and are
  released with it.
- Native code respects GC rooting and ownership. The summary handle is
  closed exactly once, including when a summary fails or is cancelled.
