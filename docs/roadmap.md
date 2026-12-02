# Roadmap

An analyst opens a dataset, explores it at the prompt and in the viewer, and
keeps the useful steps as a readable `.rp` program that compiles to R/dplyr,
Python/Polars or DuckDB SQL. The [specification](spec/README.md) defines
semantics and [conformance](spec/conformance.md) pins them; this page lists
only what is not yet built, in the order it is built.

Each milestone ships when everything in it is done, every suite is green on
Linux, macOS and Windows, and CI passes at the tagged commit. `0.1.0` is
complete Rupam for serious analysis: every conformance case active and passing
on every target, except the agent protocol's, which stay pending; and the
acceptance analyses at the end of the milestone run end to end. Today 77 of
156 cases are active.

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
5. **The elevator demo**: reproduce Hadley Wickham's
   [Data dictionaries, parquet, & Claude](https://www.youtube.com/@PositPBC)
   (Data Science Lab, 23 June 2026). It cleans NYC elevator data while
   keeping an R script, a YAML data dictionary and a cleaned Parquet file in
   step. In Rupam, the same analysis infers types from the dictionary, states
   each analytical decision explicitly, locks the snapshot, and exports
   native R. It goes in `examples/elevators`, as an integration test and as
   the first recorded demo.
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

## 0.1.0-beta.0: one codebase

A full consolidation before features resume: unify overlapping abstractions,
collapse duplicated mechanisms, delete dead code and needless indirection,
and standardise naming, error handling and module shapes across the compiler,
session, readers and backends. Behaviour is unchanged unless a conformance
case or spec edit says otherwise. Report lines, modules and build time
before and after.

## 0.1.0-beta.1: broadly useful

1. **Detached sessions by default** ([brief](briefs/detached-session.md)), so
   Rupam runs before any target is installed.
2. **Quarto documents compiled from Rupam**: author a `.qmd` with Rupam code
   cells, and `rupam render` compiles it with a chosen engine (R or Python)
   into a document Quarto renders with stock R or Python. HTML output offers a
   per-cell switch between the original Rupam and the generated code, or
   shows only the generated code, so a reader sees a document fully in their
   own language. `rupam compile --to quarto` also turns a plain `.rp` analysis
   into such a document.
3. **Positron**: the language server, viewer and REPL as a Positron
   extension.

## 0.1.0-beta.2: locked analysis

1. **One snapshot, evidence from the single read**: one canonical input
   snapshot across preview, proof checking and export (C22, C90, C96). The
   read collects the evidence obligations demand (presence and NaN counts,
   bounds, few distinct values), recorded in the lock.
2. **Evidence and locking**: incremental `:lock`, `:unlock`, `:refresh`,
   schema discovery accepted by lock, obligations discharged by locked
   evidence, and presence from evidence.
3. **Exhaustiveness from evidence**: `match` over values whose arms cover the
   locked domain is accepted, and a new value makes the relock fail with
   `nonexhaustive-match` naming it (C158, C159).

## 0.1.0-beta.3: the interactive workflow

1. **Transparent inference**: an analyst asks why a column is not optional,
   why a join preserves uniqueness, or why a reduction needs a missing-value
   decision. The compiler answers with the supporting facts and their
   provenance: the rule, the source span, the contract or the lock evidence.
   It builds on the requirement origins recorded since alpha.2.
2. **A full language server**: hover shows a binding's type, schema, facts
   and their provenance; completion is schema-aware; code actions apply
   mechanical fixes; diagnostics carry related locations. A TextMate grammar
   for editors without LSP.
3. **Diagnostics for people coming from R and OCaml**: every diagnostic
   reviewed for clarity, with mechanical fixes for R habits (`na.rm`, `%>%`,
   `$`, `NA`, `<-`, C131) and OCaml habits (`let ... in` where a block is
   meant, `fun`, `|>` precedence, `;;`).

## 0.1.0: complete Rupam

1. **Guarded evaluation in Core**: active rows and the enclosing group
   represented together (C110, C119, C121, C123; fixes C11 on dplyr).
2. **Strict mode and restricted columns**: strict mode and effect sets (5
   cases); restricted columns (3 cases).
3. **Session**: an explicit state machine (base revision, pinned inputs,
   pending work, publication outcome, cancellation or worker loss), save and
   export by backward slicing (C164), `:probe`, `??term` search and
   comment-preserving `:save`.
4. **Semantic data diffs and lineage**: compare two results or two snapshots
   by keys and schema, not by bytes (rows added, removed and changed, columns
   whose type or presence changed), and trace each output column to the
   inputs and steps it came from.
5. **Advanced relational operations and schema algebra**: the relational
   extensions in [Future](spec/future.md) (set operations, non-equi and
   rolling joins), and schemas as values that can be combined, compared and
   checked.
6. **Comprehensive descriptive statistics**: quantiles, robust measures,
   correlation, cross-tabulation and frequency tables in the standard
   library, each with stated missing-value and empty-group behaviour, agreeing
   on every target.
7. **R and Python interoperability beyond compilation**: call typed R and
   Python functions from Rupam, and hand results to an R or Python session as
   native objects, through the Arrow boundary with declared types.
8. **Release**: documentation, `rupam env`, realistic end-to-end examples on
   every target, and an audit: every algorithm log-linear at worst, spec
   deviations removed.

**Acceptance analyses.** `0.1.0` ships when each of these runs from raw files
to a locked, compiled program with identical results on every target, in
`examples/` and the integration suite:

- The elevator analysis from alpha.3, end to end.
- Clean a messy CSV: types, missing tokens, strings and regex, timestamps in
  several zones, conversions, and a contract that rejects bad rows.
- Join several tables on contracted keys, with coverage and cardinality
  checked, then reshape wide to long and back.
- Grouped summaries and helpers written in Rupam (a correlation, a robust
  standardisation) with missing values handled explicitly.
- A time series: ordered windows, date flooring and gaps filled with
  `complete`.
- Categorical recoding with `match` whose exhaustiveness is proved from the
  locked data, failing on relock when a new category appears.
- A 10 GB input checked, locked and previewed at the drive's speed.

Out of scope for `0.1.0`: statistical modelling and plotting; results are
exported to R or Python for those.

## 0.2.0: reuse

- **Modules**: `import helpers` from another `.rp` file, with helpers checked
  once and their schemes exported, so a collection of analyses shares one
  definition. Package management waits.

## Later

- Results across sessions, incremental compiler queries, evidence retained as
  indexes, and incrementally maintained results, each once a profile shows
  the need ([results brief](briefs/result-architecture.md), part 4).
- Dune package management once its Windows support is stable.
- Nominal types and units.
- Package export, test blocks and `repeat` ([Future](spec/future.md)).
- Optional OxCaml release builds for Linux and macOS.
- Test coverage with `bisect_ppx` once it supports current dependencies.
- **Bidirectional data-dict interoperability**: write data dictionaries from
  Rupam's contracts and locked evidence, not only read them.
- **Query optimisation and out-of-core execution**: plan-level rewrites in
  TransformIR, and results larger than memory on every target.
- **Mechanized verification of the language and compiler**: Lean 4 proofs of
  the [metatheory](theory/metatheory.md) over the alpha.4 interface, checked
  against the reference evaluator on shared fixtures.
- **Human and AI comparative evaluation**: analysts and agents doing the same
  analyses in Rupam, R and Python, compared on correctness and time
  (pull request 6 starts this).
- The [notebook](spec/notebook.md) over the session.
