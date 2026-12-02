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
   and CI on standard cached steps. First, because every later step is
   cheaper with it.
1. **Principal types for helpers** (pull request 9,
   [brief](briefs/helper-inference.md)): one HM(X) solver over types, shapes
   and presence, with missing policies as implicit parameters. Each helper is
   elaborated once, with its requirements in its principal scheme
   ([theory](theory/inference.md); C62, C101, C160, C161, C162, C165, C37).
2. **A smaller checker** (pull request 12, stacked on 9): one index solver,
   one type representation, one requirement mechanism; no change in
   behaviour.
3. **Many-group summaries in dplyr**: `summarize(..., by = id)` over 60,000
   groups ran for minutes in R. First time it on `main`, then profile which
   per-group wrapper (`rp_checked`, `rp_present`, `rp_vreduce`) or
   lowering costs it, and lower grouped reductions to dplyr's vectorised
   forms. Add a many-group case to the differential and integration suites.
4. **Property-based testing** ([brief](briefs/property-testing.md)):
   type-directed generators, targets against the reference, extraction and
   round-trip properties, shrinking to pending fixtures, fuzzing the parsers.
5. **One definition per rule** ([brief](briefs/language-core.md)):
   `elaborate.ml` split into `Solve`, `Infer`, `Verbs`, `Lower` and
   `Elaborate`; verbs and builtins from one table that generates docs,
   completion and hover; one lowered form shared by dplyr and Polars; one
   source for conformance cases.
6. **Reread and simplify**: the whole workspace, breaking changes allowed,
   every module behind an `.mli`, cruft deleted, before alpha.3's grammar is
   written on top.

## 0.0.0-alpha.3: the full grammar, fast files, agents

1. **The full transformation grammar** ([brief](briefs/transformation-grammar.md)),
   written once against the smaller checker:
   1. order: windows, `slice_min` and `slice_max`, order as a requirement
      (C71, C72, C73, C108, C121);
   2. `across` (C77, C106);
   3. reshaping (C74, C75, C76, C115);
   4. `bind_rows`, `expand` and `complete` (C78, C80, C81);
   5. `Table([...])`, `lookup` and table parameters (C79, C126, C137);
   6. `validate` (C109).
2. **B2T2 in full**: every program in the
   [Brown Benchmark for Table Types](https://github.com/brownplt/B2T2) runs
   in `examples/b2t2` on every target, and [the datasheet](b2t2.md) records
   each as supported. Where the benchmark needs something the spec lacks,
   decide it in the spec first.
3. **Fast files** (stack 17: pull requests 5, 14 and 15): self-contained Talon
   readers with no DuckDB or nanoarrow in `rupam.exe`, the native CSV pass,
   lazy sources, rows on demand and the bounded session cache
   (`lazy-execution.md` on the stack).
4. **Fast results**, stacked on that:
   - **Index views**: a sort publishes a permutation of 32-bit row indices
     over the result it sorts, and a filter a selection bitmap, instead of a
     copy ([results brief](briefs/result-architecture.md), part 3);
   - **order statistics in the viewer**: the visible page of a sort comes
     from a top-k selection first, and the full permutation, quantiles and
     summaries follow in the background;
   - input-to-display latency per stage, start-up and progressive
     summaries, with no inspection waiting on the worker
     ([brief](briefs/interactive-performance.md)).
5. **Ingestion at the drive's speed**, cold and warm, on any machine
   (`instant-open.md` on the stack).
6. **The agent interface**: the analyst MCP on MCP 2026-07-28 and the session
   protocol's fixture runner ([Agents](spec/agent-interface.md), about 11
   cases), so agents and the evaluations (pull request 6) can drive Rupam.
7. **Errors for people coming from R and OCaml**: structured diagnostics with
   mechanical fixes for R habits (`na.rm`, `%>%`, `$`, `NA`, `<-`, C131) and
   OCaml habits (`let ... in` where a block is meant, `fun`, `|>` precedence,
   `;;`, pattern syntax). Each is a pending conformance case first.
8. The demo recorded again at 1080p30.

## 0.0.0-alpha.4: the language as an interface, and the website

1. **The language as an interface** ([brief](briefs/language-interface.md)):
   every construct declared once with its syntax, typing rule, evaluation
   rule, lowering, documentation and cases; spec tables, editor support and a
   Lean definitions file generated from it, with a property test that the
   checker agrees.
2. **The website** ([brief](briefs/website.md)): Astro, with the language
   reference generated by an OCaml executable from the interface, built and
   link-checked on every pull request, and deployed to GitHub Pages per
   release with versioned references. All prose is handwritten by the author.

## 0.0.0-alpha.5: Rupam in the browser

1. **Platform separation** ([brief](briefs/compiler-platform-separation.md)):
   execution and result services behind interfaces, and bounded host
   materialisation.
2. **DuckDB SQL target** (`sql-duckdb`): a third language run through a
   DuckDB host process, so `rupam.exe` links no C++; the same conformance and
   differential suites, with adapters where SQL semantics differ (integer
   overflow, NULL ordering).
3. **The browser compiler**: wasm_of_ocaml, a duckdb-wasm worker running
   `sql-duckdb`, virtual
   inputs, and exports in every language, all without R or Python.
4. **Try Rupam**: the website's playground with preloaded datasets.

## 0.1.0-beta.1: integrations

1. **Detached sessions by default** ([brief](briefs/detached-session.md)),
   so Rupam runs before any target is installed.
2. **data-dict, exemplary**: contracts imported, validated and locked from
   data-dict with no manual schema, the contract conformance cases active,
   and one complete worked example.
3. **Positron**: the language server, viewer and REPL inside Positron, as an
   extension.
4. **Quarto as a compilation target**: `rupam compile --to quarto` writes a
   `.qmd` document. Rupam's markdown and comments become prose, and each item
   becomes an R or Python chunk in the chosen target, with the same code a
   script export emits. The document renders with stock Quarto, no Rupam
   engine needed; a lock and conformance tests check it as they check scripts.

## 0.1.0: complete Rupam

In implementation order; each step unlocks the conformance cases named.

1. **One snapshot, evidence from the single read.** One canonical input
   snapshot across preview, proof checking and export (C22, C90, C96). The
   read that digests and infers also collects the evidence obligations
   demand: presence and NaN counts, bounds, and distinct values when a column
   has few, recorded in the lock as discharged obligations
   ([Projects](spec/projects.md#locks)).
2. **Evidence and locking**: incremental `:lock`, `:unlock`, `:refresh`,
   schema discovery accepted by lock, and obligations discharged by locked
   evidence (about 13 cases). Presence from evidence (`mean(x, missing =
   skip)` refined to `Float` when every group has a present value).
3. **Exhaustiveness from evidence**: a `match` or `match?` over values
   (strings as well as ranges) whose arms cover the locked snapshot's domain
   is accepted, carrying the uncovered domain as a latent requirement; a new
   value in the data makes the lock stale and the relock fails with
   `nonexhaustive-match` naming it, before anything runs. Range patterns
   reject overlaps and name uncovered intervals (C158, C159).
4. **Contract validation**: required, range, NaN and infinity in sources, keys
   and foreign keys, malformed fields (about 9 cases).
5. **Guarded evaluation in Core**: active rows and the enclosing group
   represented together, so a guarded reduction runs once over the group when
   any row selects it (C110, C119, C121, C123; fixes C11 on dplyr).
6. **The data analysts actually have**: `DateTime` and `Time` with zones,
   parsing and arithmetic (C33, C34, C95); explicit conversions `Int()`,
   `Float()` and `String()` with wholeness established by `floor`,
   `ceiling`, `trunc` and `round` (C40, C49, C64); categorical columns as
   data-discovered enums with `as_enum`, ordered levels recorded in the lock
   ([Future](spec/future.md)).
7. **Strict mode and restricted columns**: strict mode and effect sets
   (5 cases); restricted columns (3 cases).
8. **Session**: an explicit state machine (base revision, pinned inputs,
   pending work, publication outcome; cancellation or worker loss after an
   effect but before publication); demand-driven materialisation and index
   views ([results brief](briefs/result-architecture.md), parts 2 and 3);
 save and export
   by backward slicing (C164); `:probe`, `??term` search and
   comment-preserving `:save`.
9. **Editors**: a TextMate grammar; LSP completion and hover from the shared
    checker.
10. **Release**: documentation, `rupam env` environment setup, realistic
    end-to-end examples on every target, and a whole-codebase audit: every
    algorithm log-linear at worst with small constants, accidental complexity
    and spec deviations removed, hand-written infrastructure moved to
    maintained dependencies where one fits.

**Acceptance analyses.** `0.1.0` ships when each of these runs from raw files
to a locked, compiled program with identical results on every target, in
`examples/` and the integration suite:

- Clean a messy CSV: types, missing tokens, strings and regex, timestamps in
  several zones, conversions, and a contract that rejects bad rows.
- Join several tables on contracted keys, with coverage and cardinality
  checked, then reshape wide to long and back.
- Grouped summaries and helpers written in Rupam (a correlation, a robust
  standardisation) with missing values handled explicitly.
- A time series: ordered windows (`lag`, `lead`, cumulative sums), date
  flooring and gaps filled with `complete`.
- Categorical recoding with `match` whose exhaustiveness is proved from the
  locked data, failing on relock when a new category appears.
- A 10 GB input checked, locked and previewed at the throughput the ingestion
  brief targets.

Out of scope for `0.1.0`: statistical modelling and plotting; results are
exported to R or Python for those.

## After 0.1.0

- Results across sessions, incremental compiler queries, evidence retained as
  indexes, and incrementally maintained results, each once a profile shows
  the need ([results brief](briefs/result-architecture.md), part 4).
- Idiomatic R and Python formatting of generated code beyond line breaking,
  if a light dependency or printer pass suffices.
- Replace `scripts/dev` with a `justfile` (or an equally small runner);
  formatting runs ocamlformat, air and jarl for R, and ruff for Python.
- Dune package management (`dune pkg`, `dune.lock`, `setup-dune`) once its
  Windows support is stable, replacing the opam switch, `scripts/lock-deps`
  and the `_opam` cache in CI.
- Splitting each backend into a `HOST` and a `DIALECT` once a language has a
  second table library.
- Nominal types and units.
- Modules, package export, test blocks, `repeat`, and the relational
  extensions in [Future](spec/future.md).
- Optional OxCaml release builds for Linux and macOS (Flambda 2, unboxed
  types), skipped on Windows until OxCaml supports it.
- Test coverage with `bisect_ppx` once it supports current `cmdliner` and
  `ppxlib` ([Future](spec/future.md#test-coverage)).
- Lean 4 proofs of the [metatheory](theory/metatheory.md) in `formal/`,
  checked against the reference evaluator on shared fixtures.
- The [notebook](spec/notebook.md) over the session.
