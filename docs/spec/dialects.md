# Dialects

A dialect is a host language and table library.

| Dialect | Host | Libraries |
| --- | --- | --- |
| `r-tidypolars` | R | tidypolars, polars, dplyr, tidyr, arrow, lubridate, stringr, here |
| `r-dplyr` | R | dplyr, tidyr, arrow, lubridate, stringr, here, withr |
| `python-polars` | Python | polars, pyarrow |

`r-dplyr` is a compile target. Sessions, the REPL and the viewer run on
`r-tidypolars` and `python-polars` only, and choosing `r-dplyr` for one fails
with `dialect-capability`. `rupam compile --target r-dplyr` writes its code,
and `rupam lock --target r-dplyr` runs the compiled definitions once in R, so
`r-dplyr` code never carries dynamic checks. The conformance runner verifies
`r-dplyr` by running each compiled case and comparing its value with the
reference evaluator; cases whose expected outcome is a diagnostic do not apply,
since target programs run no checks.

`r-tidypolars` emits the same dplyr pipelines as `r-dplyr`, reading with
polars lazy scans, writing with `sink_parquet` and widening with polars
`pivot`, so a pipeline in a target program stays a polars lazy query until a result is
written or shown. Grouped summaries keep groups in order of first appearance
with `group_by(..., maintain_order = TRUE)`. A shared helper called inside a
table verb is inlined there, since tidypolars translates only the calls it
knows and cannot run an R function body. In the session each check is a
polars aggregate over the stage it guards; the first failing check, in source
order, raises its diagnostic. A shown result is collected in one `collect_all`
with its checks. A write collects its checks first and then streams the result
with `sink_parquet`, so a failed check writes nothing and a write never holds
the table in memory.

## Compilation

```text
source -> syntax tree with spans -> resolved names -> inferred types, shapes and refinements
       -> TransformIR -> checked locked analysis -> host syntax tree -> script, source map, manifest
```

The reference evaluator interprets the TransformIR and defines expected results
for [conformance](conformance.md). It is not the production runtime. The
compiler checks the locked analysis in the target worker; statically proved
obligations need no execution. Data-dependent obligations may be discharged
by evaluating the relevant pure computation on the locked snapshot, without
committing output effects. Cache proofs against the exact core, inputs and
host environment. Do not treat a preview sample as a proof. Snapshot domain
and schema evidence requires full evaluation of the relevant pure stage and
explicit lock acceptance. It does not establish general facts for other
function instantiations. Never reuse a numerical proof from a different
target unless the proof is independent of target semantics.

## Dialect modules

A dialect provides:

- a lowering of every supported core expression and verb to a host syntax tree;
- a capability table listing the constructs it supports;
- its adapters, packages, and readers and writers per file format.

The host language owns worker startup, host syntax printing and source mapping. Table dialects of that language share these facilities.

Each target is one module satisfying a single `BACKEND` signature: its
reserved names, worker preamble, script generation, statement and result
lowering, and table rendering. The session selects the module once per
target; no other code dispatches on the target.

Generated code avoids the runtime library, the `rp_*` functions, wherever possible. The compiler
knows every type, so it resolves type-dependent behavior while compiling and
emits native host code: equality on numbers is the host's `==`, and a constant
is written out as text instead of being formatted when the script runs. A
runtime library function is a last resort, allowed only where the host has no direct
equivalent (for example `rp_seq`), and a target program carries only the functions it
calls. Checked execution may use more of them, for the dynamic checks that code
generation erases.
A dynamic check on a column covers the rows that reach the operation: the branch
an `if` or `match` selects, and the side of `and`, `or` or `??` that runs.

The viewer compiles Rupam expressions through the same selected dialect as the REPL and script compiler.
The manifest is derived from the TransformIR, lock and capability table.

## Lowering

- A script from `rupam compile` shows a value with the `print` of R or
  Python. The printed text follows the host, so it can differ from the session
  and between targets: `5.0` prints as `[1] 5` in R, and `TRUE` as `True` in
  Python. `rupam run` prints in rupam format instead, as a session does.
  Values, tables and written files do not depend on this.
- Prefer native vectorised operations. User functions inline where useful.
  No per-row callbacks for core table expressions. Ordinary vector
  `map`, `keep`, `reduce` may use host higher-order functions when a native
  vectorised equivalent does not exist.
- Preserve sequential mutation and lexical capture. `if`, `match` and
  Boolean short-circuiting preserve guarded evaluation: an eager host
  conditional must mask operands or use another safe lowering. In a lifted
  branch, inactive elements cannot cause arithmetic or conversion failure;
  reductions keep their specified group scope. Compute a branch reduction on
  the full group, not just selected rows. Masking a reduction's input by branch
  membership is not a valid lowering. Emit no guard around a reduction that no
  row selects: its value is unused, and a session checks a reduction only where
  a row demands it.
- Prefer one readable pipeline per table expression. Hygienic intermediate
  bindings are allowed to avoid duplicate work, preserve evaluation order,
  express necessary host stages or improve clarity. Do not generate
  temporaries mechanically.
- A construct without a semantics-preserving lowering is unsupported in
  that dialect. Strict mode checks the common supported core; no silent
  substitution with a host approximation of an unsupported construct.

## Checks and adapters

Dynamic checks run in checked execution only. The session lowers
every expression with checks for Int overflow, finite results, keys, join
coverage and `missing = error`, so the REPL,
viewer and preview report them as diagnostics against the real data. Target
programs and `:code` lower the same program with those checks erased: Rupam
established the facts during development and at lock time. An obligation
Rupam cannot discharge (random-dependent arithmetic, foreign returns, effects
not fixed by the lock) is reported and blocks strict code generation rather than
becoming a check in the target program. Use a small adapter only where native semantics
differ in value; emit it only when used.

For now Rupam assumes an en-US locale wherever a host's behavior depends on
one. This is temporary and ends by 0.6.0 (see the [roadmap](../roadmap.md)).
Text order is already independent of the locale: a generated R script that
orders text sets `LC_COLLATE` to `C`, which is byte order.

| Adapter category | Required behavior |
| --- | --- |
| numeric representation | R stores `Int` and `Float` as doubles, Polars as `Int64` and `Float64`; Rupam's types keep them distinct, and `Int` columns cross Arrow and Parquet boundaries as `int64` |
| reductions | undefined statistics and empty/all-missing sums return `None`; native `Int` sums, exact under the magnitude bound; explicit policies |
| table semantics | exact join, ordering, pivot, grouping and schema rules where host defaults differ |
| ingestion | exact parsing, optionality and normalisation of NaN; reject infinity |
| display | rupam formatting; omit restricted values |

A proof justifies a target program only when it is valid for the target lock and all
possible unpinned effect outcomes. No new general dataframe runtime is
required.

A numerical obligation established by computing on locked data (a sign,
presence or bound) eliminates its check only if the computation that
established it is deterministic under the locked execution conditions, or
the obligation holds for every outcome the documented numerical tolerance
permits. Floating-point reductions whose result depends on accumulation
order, threading or vectorisation are not deterministic unless the dialect
pins their order. For those, the obligation must hold with a margin larger
than the reduction's error bound; otherwise the check remains. In
`1.0 / sum([1e16, 1.0, -1e16])` the sum is `1.0` or `0.0` depending on order,
so a nonzero divisor observed once does not remove the divisor check.

## Strict mode

Strict mode is the default. A strict program uses the portable intersection
of the designated dialects' capabilities, with no foreign imports or
dialect-specific functions. With `strict = false`, foreign imports and
dialect-specific functions are allowed, recorded in the manifest, and
restrict the program to compatible dialects.

## Effects and portability

`set_seed(seed: Int)` sets the target's random stream. `runif(n, min = 0.0,
max = 1.0)` returns a vector of uniform Float draws; `sample(xs, n,
replacement = without)` samples from an ordered vector. Counts are checked against supported host ranges; seeds are Int from 0
through 2_147_483_647; `min <= max`, and without replacement
`n <= length(xs)`. These are top-level effects, with evaluation in source
order. They lower to the target's seeded RNG. Reproducibility is relative to
its locked algorithm, versions, input and call order; R and Python need not
produce the same draws. Randomness and clock effects are allowed in strict
mode without warnings and recorded in the manifest. Clock results vary with
time unless captured as explicit inputs. A preview and a target program agree
for the same effect inputs, not necessarily for independently drawn values.

Native floating-point algorithms can differ in rounding and reduction order.
Polars, for example, divides a column by a scalar through its reciprocal, so
`x / 3.0` can differ from R in the last place.
The portable semantics define types, domains, structural rules and numerical
operations, not bitwise equality of arbitrary calculations. Small numeric
differences may affect downstream comparisons, selection, ranks or branches.
Do not promise cross-dialect value equality for numerically unstable programs.
Use the documented conformance tolerance for numerical fixtures, and compare
structural and discrete outputs exactly when they are not subject to those
numerical or effect differences.

## Foreign imports

```text
import r "stats" {
  quantile(x: [Float], probs: Float): Float?
}
```

Available with `strict = false`; `import python` is analogous. Declarations
specify scalar/vector/record types and are trusted for the foreign function's
semantics and purity. Validate returned representations and types at the
boundary. No inferred lifting of arbitrary foreign calls into table callbacks;
only a supported native expression lowering may run inside a table verb.
Foreign calls must be pure and deterministic over their explicit inputs;
functions that read hidden external state or have side effects are outside
this import mechanism. Record imports and dependencies in the manifest.

## Target programs

- Run without rupam, with the locked target interpreter and dependencies.
- Deterministic generation and formatter-friendly code. Rupam verifies the lock
  before code generation. Target programs contain no verification preamble, input
  hashing or repeated contract and snapshot validation.
- Accompanied by a source map to `.rp` spans and JSON manifest of lock digest,
  compiler version, dialect, packages, discharged obligations, remaining
  checks, and non-portable calls.

## Data interchange

Every dialect reads and writes tables through Arrow: CSV, TSV and Parquet are
parsed by the Arrow readers, so parsing and types agree by construction, and
a runtime can be replaced by any Arrow-speaking one. R and Python run in
separate worker processes with their own sessions. A table passed between
processes goes through an Arrow IPC file that both sides memory-map, so it is
shared without being copied or parsed.
