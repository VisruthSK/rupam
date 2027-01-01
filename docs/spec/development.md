# Development

Tooling for implementing Rupam. A change to the compiler, REPL or viewer must
be checkable against this specification by a command whose output a person or
coding agent can act on without reading a terminal session.

All of it is internal. The `dev/` executable links the compiler library and is
never installed; `scripts/dev` is its only entry point. The installed `rupam`
command has no debug flags, commands or environment variables.

## Setup

Every platform needs opam with OCaml 5.5.2, [uv](https://docs.astral.sh/uv/)
and R with the packages listed in `.github/r/DESCRIPTION`. In the opam switch,
install the locked dependencies:

```
opam install --deps-only --with-test --with-dev-setup ./rupam.opam.locked ./rupam-dev.opam.locked
```

- **Linux and macOS:** any switch, active in the shell that runs
  `scripts/dev`.
- **Windows:** Git for Windows, and opam's own root with a switch named
  `rupam-win`, used unless another switch is active. For `scripts/dev wsl`, a WSL distribution other than
  `docker-desktop` whose root user has an opam switch named `rupam-552`,
  with uv and R on the standard `PATH`.

The first build downloads the vendored libraries for the platform it runs on.

## Build and check

`scripts/dev` is the one entry point on every platform, run from Bash (Git
Bash on Windows). It finds the platform's toolchain itself: the project opam
switch on Linux and macOS, and on Windows the native `rupam-win` switch with
its MinGW compiler.

`scripts/dev check` builds, checks formatting and runs the unit, cram,
conformance and R and Python integration tests natively, printing one line
per suite and the tail of a failing suite's log; full logs are kept under the
build directory. `scripts/dev unit` and `scripts/dev integration` run either
half. `scripts/dev diff` shows changed expect and cram output and
`scripts/dev promote` accepts it, with LF line endings on every platform. Each
command exits nonzero on any failure.

On Windows, `scripts/dev wsl COMMAND` runs `scripts/dev COMMAND` in WSL
against the same working tree, as the unprivileged tester user, with the
build directory outside `/mnt/c`. `scripts/dev all` runs `check` natively and
then in WSL and prints one summary; on Linux and macOS it is `check`.

`scripts/dev test TARGET` runs part of a suite: a test directory
(`test/cli`), one cram file (`test/integration/lock.t`) or a dune alias
(`@fmt`). `scripts/dev watch` rebuilds and reruns affected tests on change.

`scripts/dev eval 'SOURCE'` runs a program on the reference evaluator and
every target and prints where a target disagrees, with the diagnostic code
and message. Commands that take a source path resolve it against the current
directory.

Before a suite starts, `scripts/dev` compares available memory with the
number of cores and lowers dune's parallelism when memory is short, so a
suite runs slower instead of failing partway.

### Worktrees and the build cache

`scripts/dev worktree NAME` creates branch `NAME` in `.worktrees/NAME` and
copies the ignored vendored libraries into it. Each worktree has its own build
directory, so worktrees never wait on each other's build lock, and every
build uses dune's shared cache, so a new worktree or a branch switch rebuilds
only what changed. Compilation is cached; test actions are not, because their
results depend on the installed R and Python, which the cache cannot see.

## Benchmarks

Every performance claim comes from [foil](https://github.com/VisruthSK/foil),
which runs two revisions in randomised pairs, each in its own clean worktree,
and reports the effect with a Bayesian bootstrap interval. `foil.toml` defines
the benchmarks, each a command a person waits on:

| Benchmark | Measures |
| --- | --- |
| `check-csv-cold` | `rupam check` reading a CSV evicted from the file cache |
| `check-wide`, `check-long` | `rupam check` on a generated 1,024-column program and a 256-binding, 256-stage one |
| `compile` | `rupam compile` of a generated 16-binding program |
| `stage-check-width`, `stage-check-bindings` | `rupam-dev stage`: the checker alone, 20 times, on the 1,024-column and 256-binding programs with their schemas supplied in memory |
| `stage-results` | `rupam-dev stage`: paging, a numeric summary and frequencies on the taxi trips Arrow file |
| `first-result-TARGET` | a session binding a Parquet file and fetching its first page, per target |
| `viewer-sort` | the viewer's sort as a draft, to its first sorted page |
| `groups-TARGET` | the target program joining trips to their pickup zones and summarizing by zone, per target |

`scripts/dev bench [BASE]` runs them against `BASE` (default `main`), then
reports two deterministic measurements from each revision's development
build. `rupam-dev
work` counts the work each step of a session does: items elaborated, inputs
scanned and digested, worker requests, results materialized, reused and
opened, column passes, and cells fetched and formatted. The counts come from
`rupam_work`, a virtual library whose default implementation, linked into
`rupam`, records nothing; `rupam-dev` links the counting one. `rupam-dev
measure` runs each compiler and result stage under bechamel, on programs
generated at growing width, binding count and pipeline depth, and on each
shape in `dev/shapes.ml` checked and compiled at 50 and 200 items. The report
compares the minor words each allocates per run and gives each series'
growth exponent; time is compared only by `foil`. CI runs the benchmarks in two jobs, one for the R targets and one for
the rest, on each pull request against its base, and posts everything as one
comment; nothing in it fails the build.

The inputs are real: `scripts/dev data` downloads the New York City yellow
taxi trips of January 2024 (2,964,624 rows) and the taxi zone lookup from the
city's Taxi and Limousine Commission, checks each against a pinned SHA-256,
and writes them under `bench/taxi/` as CSV, Parquet and Arrow, so every
machine measures the same bytes. Pickup times become dates and trip durations
whole minutes; the data keeps its skewed zones, its correlated missing
values and its out-of-range dates.

A pull request that claims a speed-up includes the `foil` report for each
machine it ran on, with its CPU, core count, drive and operating system,
measured cold first and then warm.

## Editing source

`scripts/dev edit` applies raw text blocks from standard input, so no shell or
language escaping stands between an edit and the file:

```
@@@ FILE path/to/file.ml
<<<<
old text
====
new text
>>>>
```

Every old block must occur exactly once, and all edits are applied together
or not at all. `scripts/dev edit --check` prints the resulting diff without
writing.

## Code structure

- Every library module has an `.mli`. The interface documents the module's
  contract through its types.
- Dialects, logical types, effects, settings, diagnostic codes and protocol
  messages are variants or records, never strings, until they are printed.
- One checker. Scalar and table expressions share resolution, inference,
  refinements and diagnostics. Stage-specific rules live behind one entry
  point that returns TransformIR.
- Values cross the worker boundary as Arrow data and typed error conditions,
  not printed text or host error messages matched by substring.

## Stage dumps

`scripts/dev stages STAGE FILE` prints one compiler stage for a source file:

| Stage | Contents |
| --- | --- |
| `tokens` | tokens with spans |
| `syntax` | syntax tree with spans |
| `resolved` | binding identities, column references, ambiguity decisions |
| `typed` | types, shapes, refinements, scopes and obligations per node |
| `transform-ir` | TransformIR with spans and obligations |
| `host` | host syntax tree before printing |
| `code` | generated code with its source map |

Output is s-expressions with spans as `file:line:col-line:col`, in a stable
order, so a dump is a valid expect-test snapshot. `--at LINE:COL` restricts a
dump to the innermost node at a position. `rupam compile FILE --emit
transform-ir` prints the same TransformIR dump from the installed compiler
without lowering or running anything.

`scripts/dev stages code --target NAME --checked FILE.rp` prints the lowering a
session runs, with its dynamic checks, instead of the target program.

`scripts/dev stages transform-ir --binding view_result FILE.rp` isolates
the latest emitted definition of a viewer result for reproduction.

## Developer MCP

`scripts/dev mcp` serves read-only development tools over stdio using the
2026-07-28 revision. Tools accept explicit source, fixture IDs or spec topics
and share the same implementation as the stage commands. The tool set
includes `check`, `tokens`, `syntax`, `typed`, `transform_ir`, `code`,
`evaluate_reference`, `conformance` for reference fixtures, and `describe`.
Each request is independent. The analyst session tools are specified in
[Agents](agent-interface.md#mcp-server).

## Diagnostic catalogue

`Diagnostic.code` is one variant with a constructor per code. From it derive
the code's name, severity, resolution kinds, `rupam explain` text, the list in
the protocol's capabilities and the reference page in `docs/`. A test fails if
a code has no explanation or no conformance fixture that produces it. Tests
assert codes, spans and resolution kinds; message wording may change freely.

## Conformance runner

The reference evaluator is the `reference` library: a direct interpreter of
typed TransformIR that defines each rule executably. Conformance, differential
tests and `rupam-dev` use it; it is never a target and is not linked into
`rupam`.

`scripts/dev conformance [ID...]` runs the fixtures
in `test/conformance/`, all or the ones named, on the reference evaluator;
with `--targets`, or `--target NAME` for some, it runs them on the dialects.
A fixture is the one place its case is written: its title, the spec section
it tests (`tables.md#keys-and-joins`), the program and expected outcome as
[Conformance cases](cases.md) lists them, then source, public inputs, targets,
the expected logical type, value or diagnostic code, and a status:

| Status | Outcome |
| --- | --- |
| `active` | must pass on the reference evaluator and every listed dialect |
| `pending` | runs; a pass is reported as `now passes` and fails the run until promoted |
| `dialect` | active only on the listed dialects; the reason is recorded |

A fixture whose section is in `b2t2.md` belongs to the B2T2 benchmark, and its
title names the item it covers. `scripts/dev b2t2` runs these, also with
`--targets` or `--target NAME`, and counts the passing, pending and failing
items of each part of the benchmark. An item without a fixture is an error, and
so is a pending one without a reason. [The datasheet](../b2t2.md) is generated
from the same fixtures.

The runner compares results by the rules in [Conformance](conformance.md) and
prints counts per status, then each failure with expected and actual output and
the dialect it occurred in.

## Tests

- **Expect tests** (`ppx_expect`) for printers, type display, stage dumps and
  the lowering of single expressions.
- **Cram tests** (`test/cli/*.t`) for the command line, the session protocol
  and REPL transcripts. **Integration tests** (`test/integration/*.t`, the
  `@integration` alias) compile and run programs in R and Python and print
  their results, so agreement between dialects is a snapshot diff.
  `scripts/dev promote` accepts intended changes.
- **Generated dplyr programs** (the `@generated` alias) are the conformance
  fixtures compiled to dplyr. Each one runs in a rule of its own, so it runs
  again only when the program, its data, R or a package changes, and its result
  is compared with the fixture every time. On a pull request, CI restores the
  results of programs that have not changed; `main` runs every program.
- **Viewer frames.** The viewer renders to an in-memory cell grid at a fixed
  size. A test drives it with keys and compares frames as text.
- **Differential tests** (`qcheck`). Generate well-typed TransformIR programs and
  matching tables, run the reference evaluator and each installed dialect, and
  compare by the conformance rules. Shrink a failure and write it as a
  `pending` fixture. Generated programs are table pipelines and closed
  values alone, in lists and in tuples, so both the table and the value
  lowerings are compared. `scripts/dev property` runs them against the
  reference evaluator and `scripts/dev property targets` against every
  dialect, with seed 0 unless `RUPAM_PROPERTY_SEED` names another or `random`.
  A run fails when any verb appears in too few checked programs. Pull requests
  run exactly `scripts/dev property targets`; a nightly run uses a random seed
  at a larger scale.
- **Round trips.** `fmt` is idempotent and preserves the syntax tree; printing
  a type and parsing it gives the same type.

The integration tests use the project's `uv` environment for Polars, which
also reads their Parquet outputs.

## Transcripts and fixture capture

Without a terminal, `rupam repl` reads submissions from standard input and
writes deterministic output: no colour, fixed width, no timing. Cram tests use
this directly. `scripts/dev fixture ID FILE` runs a source file and writes a
`pending` conformance fixture with its source and, under `[observed]`, the
logical type, value or diagnostic it produced. The correct outcome goes under
`[expect]` by hand, so a captured failure never counts as a pass. Restricted
values are never written. Given a failure directory from `scripts/dev property`
instead of a file, it also copies the failure's data into
`test/conformance/data`, so a shrunk counterexample becomes a pending fixture
in one step. A captured case has no title, section, program or expected
outcome until they are written; [Conformance cases](cases.md) lists it as not
yet described, and it cannot be active without them.

## Tracing

`scripts/dev trace FILE` runs a source file or transcript and records a Chrome trace of parse, check, lower, worker
request, Arrow publication and paint, with the counters required by
[Performance](performance.md): checker invalidations, worker submissions,
input scans, Arrow bytes copied, retained mappings, allocations and formatted
cells. Worker spans include the generated code and the reply's size.
`scripts/dev log worker,checker FILE` prints textual logs for the named subsystems.

## Developer protocol

The `dev/` executable can serve the [session protocol](agent-interface.md#session-protocol)
with additional operations: `stages`, `conformance`, `fixture`, `trace` and
`transform-ir` (TransformIR and obligations of an item). A coding agent working on
the compiler uses it against the library it has just built.

## Dependencies

Prefer a maintained library to hand-written code when it builds on the project
switch and in the Windows release build.

| Library | Use |
| --- | --- |
| `ppx_yojson_conv` | JSON for locks, manifests, the worker protocol and the session protocol |
| `ppx_deriving_jsonschema` | JSON Schema for session and MCP tool inputs |
| `jsonrpc` | JSON-RPC message types for the session protocol and MCP server |
| `linol` | language server framing and dispatch when editor work resumes |
| `digestif` | streaming SHA-256 of locked inputs and manifests |
| Menhir incremental API and `.messages` | prefix checking, completion at a cursor, syntax error messages |
| `sedlex` | Unicode lexing and code-point positions |
| `ppx_expect`, `ppx_sexp_conv` | expect tests and stage dumps |
| `qcheck-core` | differential and round-trip tests |
| `logs`, `fmt` | logging and pretty printing |
| `trace`, `trace-tef` | Chrome traces |
