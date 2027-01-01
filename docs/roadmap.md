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
boundary (see Before 1.0.0). Today 388 of 443 cases are active.

From alpha.4, formal verification is continuous, not a backlog. Every new
construct gets formal semantics. A change to existing semantics
regenerates its definitions, and existing proofs keep passing. Unproved
obligations are tracked explicitly, and every trusted dependency and
assumption is documented. Anything small enough to prove is proved when it
lands.

Every release before `1.0.0` may break syntax, semantics, configuration,
protocols and file formats whenever that simplifies the language or its
implementation. Stability starts at `1.0.0`.

`0.0.0-alpha.1` shipped for Linux (x86-64, arm64), macOS (arm64, x86-64) and
Windows.

## 0.0.0-alpha.2: a checker to trust

0. **A fast developer loop**, done in
   [pull request 20](https://github.com/VisruthSK/rupam/pull/20): every
   platform from `scripts/dev`, a shared dune cache, benchmarks with `foil`,
   and CI on standard cached steps.
1. **Principal types for helpers** ([pull request
   9](https://github.com/VisruthSK/rupam/pull/9)): one HM(X) solver over types,
   shapes and presence, with missing policies as implicit parameters
   ([theory](theory/inference.md); `nested-reduction-group-scope`,
   `helper-through-higher-order-helper`, `helper-over-captured-int`,
   `number-parameter`, `column-helper-type`, `lifting-over-vectors`,
   `vectors-different-lengths`).
2. **A smaller checker** ([pull request 12](https://github.com/VisruthSK/rupam/pull/12)): one index solver,
   one type representation, one requirement mechanism, each requirement with
   its origin.
3. **Refinement-carrying predicates**: a helper that returns a Boolean carries
   the propositions its body establishes, as latent propositions do in Typed
   Racket. So `adult(age) := age >= 18` used in `filter(adult(age))` refines
   `age` exactly as `filter(age >= 18)` does, and the same holds for presence
   tests, numeric bounds and relations between columns. Extracting a predicate
   never loses what the checker knew. With it come **inferred refinements
   without annotations**: interval and relational facts flow through filters
   and arithmetic, so after `filter(age >= 18 and age <= 65)` the checker knows
   `18 <= age <= 65`, and after `mutate(remaining = 100 - age)` that `35 <=
   remaining <= 82`. The facts come from a decidable abstract domain
   (intervals, then congruences and linear relations), never from user-written
   predicates, and keep interactive latency. Toward the research goal of one
   calculus combining Hindley–Milner, inferred (Liquid-style) refinements,
   coeffects, row polymorphism, cardinality and snapshot evidence
   ([future](spec/future.md), the working paper). Done in [pull request
   26](https://github.com/VisruthSK/rupam/pull/26): propositions in helper
   schemes; interval, nonzero and residue-class facts through filters, branches
   and `mutate`; octagon relations between columns that tighten column
   intervals; refined parameter and alias annotations with
   `refinement-required`; and the domain requirements of `/`, `%`, `sqrt`,
   `log` and `^` checked against the facts, with invalid operands rejected and
   helpers passing unproven requirements to their calls; the safe helpers
   `positive`, `nonnegative`, `nonzero` and `ratio`; `n()` facts; and match
   arms refined by their patterns, with known bounds counting toward
   exhaustiveness. Still open: contract bounds as intervals
   (`interval-parameter`, waits for contract validation in alpha.3 item 4);
   discharging pending domain obligations from ingestion evidence and the lock
   (`division-by-unknown-sign`, with the evidence work); a dynamic check that
   names the violated domain, which needs guarded evaluation (alpha.3 item 6)
   so that it never fails on rows a guard excludes; and the formal semantics of
   the refinement rules, part of the Refinements row of full formal
   verification (Before 1.0.0).
4. **Many-group summaries in dplyr**: done in
   [pull request 40](https://github.com/VisruthSK/rupam/pull/40). Over
   60,000 groups and 600,000 rows, a script with seven summaries took 21 to
   24 seconds in R on Linux with dplyr 1.1.4 and 9.3 seconds on Windows with
   dplyr 1.2.1; it now takes 5.2 to 6.8 seconds on Windows, against 1.7 to
   1.9 seconds for r-tidypolars. Grouped reductions keep the idiomatic per-group
   `summarise`, with typed missing values in place of `if_else(all(is.na))`
   wrappers. `r-dplyr` is now a compile target: sessions run on
   `r-tidypolars` and `python-polars`, and CI runs each compiled `r-dplyr`
   case against the reference evaluator. Counts were done in
   [pull request 21](https://github.com/VisruthSK/rupam/pull/21).
5. **Property-based testing** with QCheck. Done in pull requests
   [32](https://github.com/VisruthSK/rupam/pull/32) and
   [39](https://github.com/VisruthSK/rupam/pull/39): type-directed generators
   for every implemented verb, every dialect against the reference, format
   round trips, definition order, helper extraction and inlining, `:save` and
   reload, paged results against the whole, the lock against the session's
   schemas, and mutation fuzzing of the source parser and the Arrow result
   reader. A failure is shrunk and recorded with its data, and `scripts/dev
   fixture ID DIR` makes it a pending fixture. Extraction found two checker
   bugs (`extracted-helper-presence`, `extracted-helper-promotion`). Left for
   later: the CSV reader against Arrow's reader waits for the Talon readers
   (pull request 5), and coverage-guided fuzzing with Crowbar and AFL needs the
   dependency added to the switches.
6. **One definition per rule**. Done in [pull request
   12](https://github.com/VisruthSK/rupam/pull/12): the checker split into
   `Solve`, `Types`, `Requirement`, `Infer`, `Builtins`, `Template`, `Pattern`,
   `Source`, `Helper`, `Lower` and `Elaborate`; verbs declared once in `Verb`
   with typed options, and builtins in `Prelude`, with a test that the spec
   lists each one; the decisions dplyr and Polars share made once in `Dialect`;
   each verb declaration lists its conformance cases, and every verb has at
   least one. Conformance
   cases are written once, in [pull request
   48](https://github.com/VisruthSK/rupam/pull/48): each fixture carries its
   title and the spec section it tests, and `docs/spec/cases.md` is generated
   from the fixtures.
7. **Reread and simplify** the whole workspace, done in [pull request
   44](https://github.com/VisruthSK/rupam/pull/44) and the pull requests
   stacked on it, through [53](https://github.com/VisruthSK/rupam/pull/53):
   every library module, the lexer and the unit tests behind an `.mli`
   (executables have dune's implicit empty one), dead entry points removed,
   values used only inside their module hidden, and name-keyed dispatch
   replaced by variants. The spec's regex dialect ([pull request
   50](https://github.com/VisruthSK/rupam/pull/50)), path literals and the
   string escape set ([pull requests
   51](https://github.com/VisruthSK/rupam/pull/51) and
   [52](https://github.com/VisruthSK/rupam/pull/52)), ISO 8601 date formats for
   `parse_date`, `Time` values written `t"09:30"` (`time-literal`,
   `time-values`, `time-literal-checked-statically`), and `Regex` as a value
   usable wherever a pattern is (`regex-value`, `regex-name-in-str-detect`,
   `regex-name-in-matches`) landed with it.
8. **tidypolars as R's default dialect**, done in pull requests
   [29](https://github.com/VisruthSK/rupam/pull/29) and
   [31](https://github.com/VisruthSK/rupam/pull/31): `r-tidypolars` emits the dplyr
   pipelines of `r-dplyr` over polars lazy scans, and the session gathers its
   checks into the same polars query as the result. Vectors of scalars are
   atomic R vectors with typed `NA` for `None`, so sequences, indexing,
   slices, `sort`, `unique`, `coalesce`, Boolean operators, vector
   reductions, variants, `~=`, `parse_date`, number formats, and r-dplyr's
   reads, writes and pivots all lower to native R. python-polars reads,
   pivots, dates, Kleene logic, sequences and vector reductions lower to
   native Polars and Python. The runtime library remains only for dynamic checks and
   for printing values in Rupam's own text form.

## 0.0.0-alpha.3: the full grammar

1. **The full transformation grammar**
   ([brief](briefs/transformation-grammar.md)): order and windows, `across`,
   reshaping, `bind_rows`, `expand` and `complete`, table literals and
   `lookup`, `validate`. The order witness (`order-survives-filter-and-select`)
   also lets the conformance runner compare tied rows as the spec asks; until
   then it compares every sorted result exactly.
2. **B2T2 in full**: every program in the
   [Brown Benchmark for Table Types](https://github.com/brownplt/B2T2) runs on
   every target, and [the datasheet](b2t2.md) records each as supported. A
   result reached by key, name or explicit order instead of position counts as
   supported. In order: `slice_sample(n =, by =)`, and `pull(t, column)`, which
   needs a total order; vectors and records in table cells, designed for nested
   JSON from web APIs, with `nest` and `unnest`, while a table in a cell stays
   an error; selectors in `pivot_longer`, then reductions across the columns of
   a row. `cross_join` comes when joins are next changed. `col_names(t)` and
   `n_col(t)` give a table's column names and their count.
3. **The data analysts actually have**: `DateTime` with zones
   (`datetimes-different-zones`, `joining-different-key-types`,
   `newtype-needs-unwrapping`), stored as a UTC instant with the zone name in
   the type, never an offset. Zones are `"UTC"` or IANA names; a fixed offset
   such as `"+05:30"` is a static error. Full `Time` support in tables: `Time`
   columns read from files and made by `mutate` and `summarise` on every
   dialect, which alpha.2 rejects with `unsupported-column-type`; explicit
   conversions with wholeness from `floor`, `ceiling`, `trunc` and `round`
   (`float-to-int`, `conversion-out-of-range`, `guarded-conversion`); strings
   and regex; categorical columns as enums, declared or with listed levels, and
   newtypes ([brief](briefs/enums-and-newtypes.md)).
4. **data-dict, exemplary**: contracts imported, validated and locked from a
   YAML data dictionary with no manual schema, and the contract validation
   cases active (required, ranges, NaN and infinity, keys and foreign keys,
   malformed fields). Validated contract bounds become intervals the checker
   uses, so a contracted column discharges refinement and domain
   requirements (`interval-parameter`).
5. **Typed Core as the language's definition**: Core states what a checked
   program means (types, functions, domains, refinements, effects), and
   specialised IRs implement it: TransformIR for relational operations now,
   then GraphIR and ModelIR. Each IR has a typed interface to Core, so a
   model's predictions or a plot's data keep their observation domain, and
   each lowering is proved against Core separately. Settle this boundary
   in the spec and the code before alpha.4, so neither the interface nor the
   formalization assumes every computation is a table transformation.

6. **Guarded evaluation in Core**: active rows and the enclosing group
   represented together, with their Core semantics fixed before the interface
   is written (`inactive-branch-overflow`, `reduction-inside-conditional`,
   `lag-within-entry-groups`, `reduction-inside-coalesce`; fixes
   `standardize-reads-whole-column` on dplyr). The dynamic checks are
   done: they cover only the rows that reach an operation, and they name the
   violated requirement of `/`, `%`, `sqrt`, `log` and `^` and suggest a filter
   or safe helper. Core states which rows demand each operand, and the dynamic
   checks and the reference evaluator both read that rule.
7. **Row domains for helpers**, on guarded evaluation's active rows: a
   row-domain index on `Column` in the helper solver, so a helper that
   combines columns from different stages or filters is rejected at the call.
   A name bound to a column keeps the rows of its stage, and another table's
   stage cannot read it (`other-table-reads-column`).
8. **An intrinsically typed Core**: Core values exist only through checked
   constructors behind abstract types (GADTs where they pay), so an addition
   needs compatible operands and an aligned column operation needs domain
   evidence, and invalid Core cannot be built. The same holds at the
   interfaces to TransformIR, GraphIR and ModelIR. The Lean model already
   works this way for its fragments. Core and TransformIR are done. GraphIR and
   ModelIR meet the same interface (`Core.GRAMMAR`) when they are built.
   Still unchecked: whether a column exists after a join, `bind_rows` or a
   pivot whose columns come from the data, and the types of names bound by a
   pattern.
9. **A verified semantic kernel, designed**: a small checker that validates
    checked programs and each transformation's result. The large inference
    and optimisation code then needs no trust for soundness: only the kernel
    is proved. Completeness and principality still need their own proofs.
    Settle the design before alpha.4, so the interface feeds the kernel.

10. **A self-defining statistical language** (high priority,
    [brief](briefs/self-defining-language.md)): statistical operations defined
    in Rupam on a small verified set of Core primitives, native code derived
    from semantics through verified rewrites, and a total Core. It decides
    whether the alpha.4 interface declares primitives only.
11. **Theory: a contextual modal calculus** for helpers' latent requirements
    (group scope, missing policies, order), stated in `docs/theory/` and the
    Lean model, begun alongside pull requests
    [9](https://github.com/VisruthSK/rupam/pull/9) and
    [12](https://github.com/VisruthSK/rupam/pull/12). Missing policies are
    proved, including through nested helpers; group scope, order and general
    extraction equivalence remain ([metatheory](theory/metatheory.md)).
12. **Constant parameters**, done in pull request
    [73](https://github.com/VisruthSK/rupam/pull/73): a helper parameter used
    where a [constant](spec/types.md#constants) is required (a regex pattern, a
    `parse_date` format, a `floor_date` unit, a path) becomes a latent
    requirement that each call discharges with a constant, so helpers can
    take a `Regex` (`constant-parameter`,
    `constant-through-two-helpers`, `invalid-constant-to-helper`).
13. **Numeric interpolation** ([brief](briefs/numeric-format-grammar.md)).
    Redesign the grammar after `::` and define
    portable rendering and allocation limits for width, precision and
    multibyte padding across the reference evaluator, Python and R.
14. **A smaller runtime library in target programs**
    ([rule](spec/dialects.md#dialect-modules)). Remove each `rp_*` function the
    compiler can resolve from types. Values of known types print and compare
    without `rp_show` and `rp_equal`. A helper whose code depends on the type
    it is called with, such as `render(x) := "<{x}>"`, stays inlined: a target
    program never gets one function for each type.
15. **The remaining parsers**: `parse_datetime` and `as_enum`, each an
    error on invalid text with an `_or_none` alias, as the other parsers are
    now.
16. **A console that stays responsive**
    ([brief](briefs/result-architecture.md)): a submitted entry runs without
    blocking the interface, so finished results still scroll, summarize and
    complete while it runs; a column summary does not wait for a running
    preview; and latency budgets for each are tested.

## 0.0.0-alpha.4: the language as an interface, and fast files

1. **The language as an interface** ([brief](briefs/language-interface.md)):
   every construct declared once with its syntax, typing rule, evaluation
   rule, lowering, documentation and cases. Spec tables, editor support and a
   Lean definitions file are generated from it.
2. **The website** ([brief](briefs/website.md)): Astro, with the reference
   generated by an OCaml executable from the interface, built in CI, with
   every release archived as its own self-contained versioned site. All prose is handwritten by the author. The Research
   page links the [working paper](https://www.visruth.com/drafts/Rupam.pdf).
3. **Beautiful emitted code**: every generated R script passes `air format`
   and `jarl check` unchanged, and every Python script passes `ruff format` and
   `ruff check` unchanged. Checked in CI on the conformance and example
   outputs, by changing the printers, not by post-processing.
4. **Fast files** ([stack 17](https://github.com/VisruthSK/rupam/stack/17): [5](https://github.com/VisruthSK/rupam/pull/5), [14](https://github.com/VisruthSK/rupam/pull/14) and [15](https://github.com/VisruthSK/rupam/pull/15)): self-contained Talon
   readers with no DuckDB or nanoarrow in `rupam.exe`, the native CSV pass,
   lazy sources, rows on demand and the bounded session cache.
5. **A memory-safe native layer** ([brief](briefs/native-safety.md)): the
   handwritten C (CSV kernels, BLAKE3 and compression bindings) replaced by
   a small safe-Rust library built from maintained crates, linked statically
   into the native build, with Talon's unchecked OCaml accesses removed
   separately. Each substitution is kept only if it matches the current
   semantics and performance, and the unsafe dependencies that remain are
   inventoried and verified or eliminated. Checked CSV inspection, UTF-8
   validation, partition independence, bounded decoding and failure
   atomicity are the first properties established.
6. **Fast results**, stacked on that: index views (a sort as a permutation, a
   filter as a selection bitmap) and order-statistics sorting in the viewer,
   with input-to-display latency per stage
   ([brief](briefs/interactive-performance.md),
   [results brief](briefs/result-architecture.md)).
7. **Ingestion at the drive's speed**, cold and warm, on any machine
   ([brief](https://github.com/VisruthSK/rupam/blob/lazy/docs/briefs/instant-open.md) on stack 17).
8. **Measurement units and nominal types**: zero-cost newtypes whose values
   never implicitly mix, and units checked through arithmetic, declared
   in the interface and formalized with it.
9. **Many files at once**: read every file that a pattern matches into one table.

## 0.0.0-alpha.5: agents and the browser

1. **The Session's abstract model**: a state-transition model of the session
   (revisions, pinned inputs, pending work, publication, cancellation, worker
   loss, forks, result lifetimes), written down with its invariants. The MCP
   and the browser worker are built against it, and what they expose informs
   the design before beta.1 implements it in full.
2. **The agent interface**: the analyst MCP on MCP 2026-07-28 and the session
   protocol's fixture runner ([Agents](spec/agent-interface.md)), described by
   the alpha.4 interface. Everything the checker knows is inspectable through
   it:
   - every inference, constraint and requirement;
   - every diagnostic with its fixes;
   - every evidence dependency;
   - every analytical decision, with its provenance.

   Protocols may break freely before 1.0.0.
3. **Platform separation** ([brief](briefs/compiler-platform-separation.md)):
   execution and result services behind interfaces, bounded host
   materialisation.
4. **DuckDB SQL target** (`sql-duckdb`): a third language run through a DuckDB
   host process, with the same conformance and differential suites.
5. **The browser**: wasm_of_ocaml and a duckdb-wasm worker running
   `sql-duckdb`, virtual inputs, exports in every language without R or
   Python, and the website's Try Rupam playground with preloaded datasets.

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
compiler, session, readers and backends. Report lines, modules and build time
before and after.

**Errors and warnings**: every message says what failed, shows the source with
each contributing part labelled, explains why, and gives a fix where there is
one, following Rust's guide. The item covers the new printed layout, a rewrite of
every existing message, and the design for warnings. That design includes
`warn(condition, message)` beside `assert`: a session reports the warning and goes
on, and generated scripts leave it out.

## 0.1.0-beta.1: the session, broadly useful

1. **The Session state machine**, implemented from the alpha.5 model as a typed
   state machine:
   - fast: no transition scans data or blocks input;
   - its invariants stated in Lean and tested against the implementation;
   - the MCP and the browser worker moved onto it;
   - save and export by backward slicing (`save-one-binding`), `:probe`,
     `??term` search and comment-preserving `:save` built on it.
2. **Detached sessions by default** ([brief](briefs/detached-session.md)), so
   Rupam runs before any target is installed.
3. **Quarto documents compiled from Rupam**: author a `.qmd` with Rupam code
   cells. `rupam render` compiles it with a chosen engine (R or Python) into a
   document that stock Quarto renders. HTML output offers a per-cell switch
   between the Rupam source and the generated code, or shows only the
   generated code. `rupam compile --to quarto` turns a plain `.rp` analysis
   into such a document.

## 0.1.0-beta.2: locked analysis and source maps

1. **One snapshot, evidence from the single read**: one canonical input
   snapshot across preview, proof checking and export
   (`input-changed-after-validation`, `input-changes-during-analysis`,
   `proved-obligations-emit-no-checks`), with the evidence obligations demand
   recorded in the lock. The evidence comes from one fused scan when a file is
   read (presence, bounds, nonzero, positivity, exact representability), run
   asynchronously so input and rendering never wait on it.
2. **Evidence and locking**: incremental `:lock`, `:unlock`, `:refresh`,
   schema discovery accepted by lock, obligations discharged by locked
   evidence, and presence from evidence. Pending domain obligations over
   data, such as an unproven divisor, are listed by the session, discharged
   by that evidence, recorded by `:lock`, and block strict code generation while
   unresolved (`division-by-unknown-sign`).
3. **Exhaustiveness from evidence** (`overlapping-range-patterns`,
   `gap-between-range-patterns`).
4. **Complete semantic source maps**: generated R, Python and SQL, host
   failures and Quarto cells map back to the Rupam expressions they came
   from, for every construct.

## 0.1.0-beta.3: the interactive workflow

1. **The session proved**: the beta.1 invariants proved in Lean.
2. **Transparent inference**: an analyst asks why a column is not optional,
   why a join preserves uniqueness, or why a reduction needs a missing-value
   decision. The compiler answers with the supporting facts and their
   provenance: the rule, the source span, the contract or the lock evidence.
   The same answers reach agents through the MCP.
3. **A full language server**: hover shows types, schemas, facts and their
   provenance; completion and code actions come from the beta.0 declarations;
   diagnostics carry related locations. A TextMate grammar for other editors.
4. **Positron**: the language server, viewer and REPL as a Positron
   extension.
5. **Diagnostics for people coming from R and OCaml**: every diagnostic
   reviewed, with mechanical fixes for R habits (`na.rm`, `%>%`, `$`, `NA`,
   `<-`, `r-idioms`), OCaml habits (`let ... in` where a block is meant, `fun`,
   `|>` precedence, `;;`) and Windows paths (`backslash-in-path`).

## 0.1.0: complete Rupam

1. **Strict mode and restricted columns** (8 cases).
2. **Semantic data diffs and lineage**: compare results or snapshots by keys
   and schema, and trace each output column to its inputs and steps.
3. **Advanced relational operations and schema algebra**: set operations,
   non-equi and rolling joins, and schemas as values.
4. **Comprehensive descriptive statistics**: quantiles, robust measures,
   correlation, cross-tabulation and frequency tables, each with stated
   missing-value and empty-group behaviour.
5. **R and Python interoperability beyond compilation**: typed foreign calls,
   and results handed to an R or Python session as native objects through
   the Arrow boundary. A program that uses only the portable core must give
   the same result on every target. A program that calls foreign functions
   is target-specific: it must check and run on its declared target, and
   conformance compares it only there.
6. **Oldest supported dependencies**: for each package Rupam needs in R and
   Python, find the oldest version on which every case passes, lower the floor
   to it, and run the oldest combination in CI.
7. **Release**: documentation, `rupam env`, realistic examples on every
   target, and an audit. Every operation's cost is near-linear in its input
   and output: log-linear at worst in the input, plus the size of the output
   for operations whose output can exceed it, such as `expand`, `complete`
   and cross joins.

**Release criterion.** `0.1.0` ships when every conformance case is active
and passes on every target where it applies (agent-protocol fixtures
included, since alpha.5 runs them), and when every acceptance analysis runs
from raw files to a locked, compiled program with identical results:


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

## 0.2.0: the interactive workflow

Entirely about working with data interactively:
- the reactive [notebook](spec/notebook.md) over the session, with cells as
  bindings, re-evaluated from the dependency graph and saved as ordinary
  `.rp` source;
- live drafts that recheck and re-preview as the analyst types;
- viewer filters and sorts as verbs that can be saved into source;
- `:probe` and inspection everywhere;
- editor performance: completion, hover and diagnostics within one frame on
  large projects, from incremental checking of the edited binding only.
- results across sessions, first as persisted results keyed by their inputs
  and computation.

## 0.3.0: performance

- **Profiling the whole system**: CPU, allocation and memory profiles of the
  compiler, session, readers and both workers on representative analyses,
  cold and warm, on several machines. Fix what they show, to cut memory and
  runtime cost; record each before and after with `foil`.

- **Query optimisation**: plan-level rewrites in TransformIR (projection and
  predicate pushdown, common subexpressions, join ordering), each proved or
  differentially tested to preserve results.
- **Incremental computation**: from the dependency graph, immutable results
  and evidence, recompute only what an edit or a changed input affects, from
  notebook cells down to the affected parts of a pipeline.
- **Out-of-core execution** on every target.
- **An OxCaml prototype** for Unix release builds: unboxed and local types
  and erasure where profiles show the boxing, and Flambda 2, measured with
  `foil`.

## 0.4.0: reuse

- **Modules**: `import helpers` from another `.rp` file, with checked schemes
  exported. Package management waits.
- **Test blocks** run on every target.
- **Bidirectional data-dict**: write data dictionaries from contracts and
  locked evidence.
- **Extensions and packages**: external developers define new statistical
  functions and reductions, nominal types and constraints, and native
  backend implementations. Each is declared through the language interface
  with its formal semantics and correctness obligations, which the
  semantic kernel checks, so statistical functionality does not depend on
  changing the compiler. This includes package management and native
  package export.

## Before 1.0.0

- **No assumed locale, by 0.6.0.** Until then Rupam assumes an en-US locale
  wherever a host's behavior depends on one. Remove the assumption: every
  result, parse and display is the same in any locale.
- **The graphics grammar first (GraphIR)**, then **the modelling grammar
  (ModelIR)**, each specified and checked like the transformation grammar,
  lowered natively to each target, and designed with its proofs in mind.
- **A statistical simulation grammar** that complements them: random
  streams, distributions and resampling, with reproducibility rules per
  target.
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
  | Elaboration and lowering | meaning preserved into Core and into every specialised IR (TransformIR, GraphIR, ModelIR) |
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

## Experiments

Tried whenever there is room, with no milestone depending on them:

- **Generalised domain and shape polymorphism**: a calculus of which
  dimensions a computation preserves, eliminates, contracts or introduces
  (`abs` preserves, `mean` eliminates, grouped `mean` reduces within
  partitions, matrix product contracts, bootstrap and posterior draws
  introduce), with dimensions that have semantic identities rather than
  sizes. It could unify lifting, grouping, horizontal reductions, matrices
  and simulation. The open problem is heterogeneous tables and irregular
  groups without losing simple inference.

## Later

- Optimising persisted results: incremental compiler queries, evidence
  retained as indexes and incrementally maintained results, each once a
  profile shows the need ([results brief](briefs/result-architecture.md),
  part 4).
- Dune package management once its Windows support is stable.
- Reading a web address, by downloading the file and then reading it.
- `repeat` ([Future](spec/future.md)).
- Test coverage with `bisect_ppx`.
- Human and AI comparative evaluation: analysts and agents doing the same
  analyses in Rupam, R and Python ([pull request 6](https://github.com/VisruthSK/rupam/pull/6) starts this).
