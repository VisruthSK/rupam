# Roadmap

An analyst opens a dataset, explores it at the prompt and in the viewer, and
keeps the useful steps as a readable `.rp` program that compiles to R/dplyr,
Python/Polars or DuckDB SQL. The [specification](spec/README.md) defines
semantics and [conformance](spec/conformance.md) pins them; this page lists
only what is not yet built, in the order it is built.

Each milestone ships when everything in it is done, every suite is green on
Linux, macOS and Windows, and CI passes at the tagged commit. `0.1.0` is
complete Rupam for serious analysis: every conformance case active and passing
on every target where it applies, agent-protocol fixtures included, and the
acceptance analyses at the end of the milestone run end to end. `1.0.0`
additionally requires full formal verification within a declared trust
boundary (see Before 1.0.0). Today 77 of 156 cases are active on `main`.

Every release before `1.0.0` may break syntax, semantics, configuration,
protocols and file formats whenever that simplifies the language or its
implementation. Stability starts at `1.0.0`.

`0.0.0-alpha.1` shipped for Linux (x86-64, arm64), macOS (arm64, x86-64) and
Windows.

## 0.0.0-alpha.2: a checker to trust

0. **A fast developer loop** ([brief](briefs/developer-loop.md)): every
   platform from `scripts/dev`, a shared dune cache, benchmarks with `foil`,
   and CI on standard cached steps.
1. **Principal types for helpers** (pull request 9,
   [brief](briefs/helper-inference.md)): one HM(X) solver over types, shapes
   and presence, with missing policies as implicit parameters
   ([theory](theory/inference.md); C62, C101, C160, C161, C162, C165, C37).
2. **A smaller checker** (pull request 12, stacked on 9): one index solver,
   one type representation, one requirement mechanism, each requirement with
   its origin.
3. **Refinement-carrying predicates**: a helper that returns a Boolean carries
   the propositions its body establishes, as latent propositions do in Typed
   Racket. So `let adult(age) = age >= 18` used in `filter(adult(age))` refines
   `age` exactly as `filter(age >= 18)` does, and the same holds for presence
   tests, numeric bounds and relations between columns. Extracting a predicate
   never loses what the checker knew.
4. **Many-group summaries in dplyr**: `summarize(..., by = id)` over 60,000
   groups ran for minutes in R. Time it on `main`, profile the per-group
   wrappers, and lower grouped reductions to vectorised dplyr.
5. **Property-based testing** ([brief](briefs/property-testing.md)) with
   QCheck: type-directed generators, targets against the reference,
   extraction and round trips, failures shrunk to pending fixtures.
6. **One definition per rule** ([brief](briefs/language-core.md)):
   `elaborate.ml` split into `Solve`, `Infer`, `Verbs`, `Lower` and
   `Elaborate`; verbs and builtins from one table; one lowered form shared by
   dplyr and Polars; one source for conformance cases.
7. **Reread and simplify** the whole workspace, breaking changes allowed, with
   every module behind an `.mli`.

## 0.0.0-alpha.3: the full grammar, and the elevator demo

1. **The full transformation grammar** ([brief](briefs/transformation-grammar.md)):
   order and windows, `across`, reshaping, `bind_rows`, `expand` and
   `complete`, table literals and `lookup`, `validate`.
2. **B2T2 in full**: every program in the
   [Brown Benchmark for Table Types](https://github.com/brownplt/B2T2) runs on
   every target, and [the datasheet](b2t2.md) records each as supported.
3. **The data analysts actually have**: `DateTime` and `Time` with zones
   (C33, C34, C95); explicit conversions with wholeness from `floor`,
   `ceiling`, `trunc` and `round` (C40, C49, C64); strings and regex;
   categorical columns as data-discovered enums.
4. **data-dict, exemplary**: contracts imported, validated and locked from a
   YAML data dictionary with no manual schema, and the contract validation
   cases active (required, ranges, NaN and infinity, keys and foreign keys,
   malformed fields).
5. **The elevator demo**, first version: reproduce Hadley Wickham's
   [Data dictionaries, parquet, & Claude](https://www.youtube.com/watch?v=jVqArueBFqA)
   (Data Science Lab, 23 June 2026), which cleans NYC elevator data while
   keeping an R script, a YAML data dictionary and a cleaned Parquet file in
   step. In Rupam the analysis infers types from the dictionary, states each
   analytical decision explicitly, and exports native R. It needs only the
   locking that exists today: `rupam lock` records the inputs' digests and
   schemas, and compiling refuses a changed input. The analysis lives in
   `examples/elevators` as an integration test, and every later release
   extends it to show that release's capabilities: the generated reference
   (alpha.4), the agent and the browser (alpha.5), Quarto (beta.1), evidence
   and exhaustiveness (beta.2), and transparent inference (beta.4).
6. **Fast files** (stack 17: pull requests 5, 14 and 15): self-contained Talon
   readers with no DuckDB or nanoarrow in `rupam.exe`, the native CSV pass,
   lazy sources, rows on demand and the bounded session cache.
7. **Fast results**, stacked on that: index views (a sort as a permutation, a
   filter as a selection bitmap) and order-statistics sorting in the viewer,
   with input-to-display latency per stage
   ([brief](briefs/interactive-performance.md),
   [results brief](briefs/result-architecture.md)).

## 0.0.0-alpha.4: the language as an interface

1. **The language as an interface** ([brief](briefs/language-interface.md)):
   every construct declared once with its syntax, typing rule, evaluation
   rule, lowering, documentation and cases. Spec tables, editor support and a
   Lean definitions file are generated from it.
2. **The website** ([brief](briefs/website.md)): Astro, with the reference
   generated by an OCaml executable from the interface, built in CI and
   deployed per release. All prose is handwritten by the author. The Research
   page links the [working paper](https://www.visruth.com/drafts/Rupam.pdf).
3. **Beautiful emitted code**: every generated R script passes `air format`
   and `jarl check` unchanged, and every Python script passes `ruff format` and
   `ruff check` unchanged. Checked in CI on the conformance and example
   outputs, by changing the printers, not by post-processing.
4. **Ingestion at the drive's speed**, cold and warm, on any machine
   (`instant-open.md` on stack 17).

## 0.0.0-alpha.5: agents and the browser

1. **The agent interface**: the analyst MCP on MCP 2026-07-28 and the session
   protocol's fixture runner ([Agents](spec/agent-interface.md)), written
   against the alpha.4 interface so tools describe the language exactly.
2. **Platform separation** ([brief](briefs/compiler-platform-separation.md)):
   execution and result services behind interfaces, bounded host
   materialisation.
3. **DuckDB SQL target** (`sql-duckdb`): a third language run through a DuckDB
   host process, with the same conformance and differential suites.
4. **The browser compiler**: wasm_of_ocaml and a duckdb-wasm worker running
   `sql-duckdb`, virtual inputs, exports in every language without R or
   Python.
5. **Try Rupam**: the website's playground with preloaded datasets.

## 0.1.0-beta.0: one body of semantic knowledge

Consolidation of code and of meaning. The same language declarations (the
alpha.4 interface) drive every place that knows what an argument may be:
argument validation, type-directed completion, file-format-aware completion,
hover, diagnostic fixes, agent suggestions and documentation. No tool keeps a
rule of its own:
- `read_csv(` followed by Tab offers `.csv` files because its argument is
  declared a CSV path;
- the same holds for column selection, enum values, join keys, missing-value
  policies and the expressions valid in context.

Fix every such shallow defect in the REPL, viewer and completion this way.
Then unify overlapping abstractions, delete dead code and needless
indirection, and standardise naming, errors and module shapes across the
compiler, session, readers and backends. Behaviour changes only through a
conformance case or a spec edit. Report lines, modules and build time before
and after.

## 0.1.0-beta.1: broadly useful

1. **Detached sessions by default** ([brief](briefs/detached-session.md)), so
   Rupam runs before any target is installed.
2. **Quarto documents compiled from Rupam**: author a `.qmd` with Rupam code
   cells. `rupam render` compiles it with a chosen engine (R or Python) into a
   document that stock Quarto renders. HTML output offers a per-cell switch
   between the Rupam source and the generated code, or shows only the
   generated code. `rupam compile --to quarto` turns a plain `.rp` analysis
   into such a document.

## 0.1.0-beta.2: locked analysis and source maps

1. **One snapshot, evidence from the single read**: one canonical input
   snapshot across preview, proof checking and export (C22, C90, C96), with
   the evidence obligations demand recorded in the lock.
2. **Evidence and locking**: incremental `:lock`, `:unlock`, `:refresh`,
   schema discovery accepted by lock, obligations discharged by locked
   evidence, and presence from evidence.
3. **Exhaustiveness from evidence** (C158, C159).
4. **Complete semantic source maps**: generated R, Python and SQL, host
   failures and Quarto cells map back to the Rupam expressions they came
   from, for every construct.

## 0.1.0-beta.3: the session

**The Session state machine**, modelled directly as a typed state machine.
It covers:
- revisions, pinned inputs and pending work;
- publication outcomes;
- cancellation, and worker loss after an effect but before publication;
- forks and result lifetimes.

It must be fast: no state transition scans data or blocks input. It comes with
a formal model whose invariants (state, revision, resource and evidence) are
stated in Lean and tested against the implementation. Save and export by
backward slicing (C164), `:probe`, `??term` search and comment-preserving
`:save` build on it.

## 0.1.0-beta.4: the interactive workflow

Everything that depends on the formal session or on a full language server:

1. **The session proved**: the beta.3 invariants proved in Lean.
2. **Re-based on the formal session**: the agent interface and the browser
   worker from alpha.5, now with the formal session's guarantees.
3. **Transparent inference**: an analyst asks why a column is not optional,
   why a join preserves uniqueness, or why a reduction needs a missing-value
   decision. The compiler answers with the supporting facts and their
   provenance: the rule, the source span, the contract or the lock evidence.
4. **A full language server**: hover shows types, schemas, facts and their
   provenance; completion and code actions come from the beta.0 declarations;
   diagnostics carry related locations. A TextMate grammar for other editors.
5. **Positron**: the language server, viewer and REPL as a Positron
   extension.
6. **Diagnostics for people coming from R and OCaml**: every diagnostic
   reviewed, with mechanical fixes for R habits (`na.rm`, `%>%`, `$`, `NA`,
   `<-`, C131) and OCaml habits (`let ... in` where a block is meant, `fun`,
   `|>` precedence, `;;`).

## 0.1.0: complete Rupam

1. **Guarded evaluation in Core** (C110, C119, C121, C123; fixes C11 on dplyr).
2. **Strict mode and restricted columns** (8 cases).
3. **Semantic data diffs and lineage**: compare results or snapshots by keys
   and schema, and trace each output column to its inputs and steps.
4. **Advanced relational operations and schema algebra**: set operations,
   non-equi and rolling joins, and schemas as values.
5. **Comprehensive descriptive statistics**: quantiles, robust measures,
   correlation, cross-tabulation and frequency tables, each with stated
   missing-value and empty-group behaviour.
6. **R and Python interoperability beyond compilation**: typed foreign calls,
   and results handed to an R or Python session as native objects through
   the Arrow boundary. A program that uses only the portable core must give
   the same result on every target. A program that calls foreign functions
   is target-specific: it must check and run on its declared target, and
   conformance compares it only there.
7. **Release**: documentation, `rupam env`, realistic examples on every
   target, and an audit. Every operation's cost is near-linear in its input
   and output: log-linear at worst in the input, plus the size of the output
   for operations whose output can exceed it, such as `expand`, `complete`
   and cross joins.

**Release criterion.** `0.1.0` ships when every conformance case is active
and passes on every target where it applies (agent-protocol fixtures
included, since alpha.5 runs them), and when every acceptance analysis runs
from raw files to a locked, compiled program with identical results:

- The elevator analysis, in its final form.
- Clean a messy CSV: types, missing tokens, strings and regex, timestamps in
  several zones, conversions, and a contract that rejects bad rows.
- Join several tables on contracted keys, with coverage and cardinality
  checked, then reshape wide to long and back.
- Grouped summaries and helpers written in Rupam, with missing values handled
  explicitly.
- A time series: ordered windows, date flooring and gaps filled with
  `complete`.
- Categorical recoding with `match` whose exhaustiveness is proved from the
  locked data.
- A 10 GB input checked, locked and previewed at the drive's speed.

## 0.1.x: the reactive notebook

The [notebook](spec/notebook.md) over the existing session: cells as bindings,
reactive re-evaluation from the dependency graph, saved as ordinary `.rp`
source with no new document format. New functionality with no breaking
change, so it ships as a minor release.

## 0.2.0: reuse

- **Modules**: `import helpers` from another `.rp` file, with checked schemes
  exported. Package management waits.
- **Test blocks** run on every target.
- **Bidirectional data-dict**: write data dictionaries from contracts and
  locked evidence.
- **Initial query optimisation**: plan-level rewrites in TransformIR
  (projection and predicate pushdown, common subexpressions), each proved or
  differentially tested to preserve results.

## Before 1.0.0

- **The modelling grammar** and **the graphics grammar**, specified and
  checked like the transformation grammar, lowering natively to each target.
- **A statistical simulation grammar** that complements them: random
  streams, distributions and resampling, with reproducibility rules per
  target.
- **Measurement units and nominal types**, for scientific computing.
- **Full formal verification (release blocker for 1.0.0).** Every construct
  has formal semantics, and machine-checked proofs show that the
  implementation respects them, within a declared trust boundary:

  | Component | Objective |
  |---|---|
  | Lexer and parser | correct interpretation of source syntax |
  | Type system | soundness of every typing rule |
  | Type inference | soundness, completeness and principality where applicable |
  | Refinements | validity of inferred numerical and relational facts |
  | Snapshot evidence | sound establishment, propagation and invalidation |
  | Elaboration | meaning preserved into Core and TransformIR |
  | Optimisation | equivalence before and after each rewrite |
  | Code generation | meaning preserved into R, Python and SQL |
  | Statistical operations | conformance to the specified numerical semantics |
  | Modelling and graphics grammars | the declared semantics implemented |
  | Session and effects | state, revision, resource and evidence invariants; permissions |
  | Agent interface | session guarantees preserved under agent operations |
  | Foreign interoperability | declared interface contracts enforced |

  The chain is: source, formal grammar, verified parsing, verified
  inference, verified elaboration, verified transformations, verified code
  generation, then execution under stated runtime assumptions. R, Polars,
  DuckDB, the OS and the hardware sit outside the boundary as explicit
  assumptions. Lean definitions alone do not suffice: the OCaml
  implementation must be proved to conform to them, or checked by sound
  translation validation.

## Later

- Results across sessions, incremental compiler queries, evidence retained as
  indexes and incrementally maintained results, each once a profile shows the
  need ([results brief](briefs/result-architecture.md), part 4).
- Query optimisation beyond 0.2.0, and out-of-core execution.
- Dune package management once its Windows support is stable.
- Package export and `repeat` ([Future](spec/future.md)).
- Optional OxCaml release builds; test coverage with `bisect_ppx`.
- Human and AI comparative evaluation: analysts and agents doing the same
  analyses in Rupam, R and Python (pull request 6 starts this).
