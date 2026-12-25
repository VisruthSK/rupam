# Performance: what is left

Open work after the audit in [pull request 43](https://github.com/VisruthSK/rupam/pull/43).
Times are from a Windows laptop; compare growth, not absolute numbers.

## Measured

The measured compiler workloads show near-linear growth between 50 and 200
items. The benchmark report gives the growth for each shape. Appending a
typed pipeline stage now takes constant time; consumers traverse the stages
in program order.
Measuring them found two more cases, now fixed: checking n scalar bindings
took O(n³), because every expression rebuilt the facts of every earlier
binding (776 ms at 800 bindings, now 4 ms), and generating code for n
helpers whose parameters share a name took O(n²) to pick fresh names
(100 ms per target at 800, now 8 ms).
`test/differential/long_session` holds a session to at most three times its
starting cost after 300 tables.

Fixed in #43:

| | before | after |
| --- | --- | --- |
| Generating R or Python for nested calls | exponential in depth | linear |
| Composed helpers, r-tidypolars session | 130 s | 3.4 s |
| Same program after 300 tables | 15.1 s | 4.6 s |
| Checking a chain of 200 helpers | 16.8 s | 4.3 s |
| Local Windows integration suite | differential alone about 20 min | 305 s |
| CI, macOS Intel | 22 min | 10 min |

## Deep helper chains

Each call instantiates the callee's scheme, and generalisation kept the
callee's internal presence variables, so along `h_i(x) := h_{i-1}(x) + 1.0`
the schemes grew by three indices a helper and allocation grew as n³.
Generalisation now identifies the presence variables it does not need
([Solving](../theory/inference.md#solving)), so the scheme has six indices at
any depth. Minor words allocated while checking the chain:

| helpers | before | after |
| --- | --- | --- |
| 50 | 12.8M | 2.9M |
| 100 | 87.1M | 10.7M |
| 200 | 635.9M | 41.4M |

Still open:

- A chain that reads its parameter again, `h_i(x) := h_{i-1}(x) + x`, still
  gains two indices a helper: there the callee's parameter is an operand of an
  exact join, not only a bound.
- Showing such a helper's type takes exponential time (2.3 s at 20 helpers),
  because `Solve.possibly_missing` follows every path through the joins.

## Wide inputs

Checking `read_csv` on a three-row file takes 0.8 s at 250 columns, 1.7 s at
500 and 19 s at 1,000, and fails with DuckDB's out-of-memory error at 4,000.
Rupam's own allocation stays flat (1.2M to 1.4M words): the time is DuckDB's
CSV detection.

Checking needs only the schema: names from the header and types from a
bounded sample, so its cost must be linear in the width and the sample, not
the file. Everything else is on demand: the full evidence scan and the
content hash run in the background after open, the lock reuses them, and
rows are read when a result is viewed (lazy execution and instant open,
#15). The Talon readers (#5) replace DuckDB's detection; when they land, rerun the
wide cases (`read`, `select` of every column, `rename`, `mutate`,
`summarize`) at 1,000 and 10,000 columns. `select`, `rename` and the pivots
filter column lists with `List.mem` against other column lists
(`verbs.ml`, `elaborate.ml`), which is quadratic in width; switch those to
string sets if the rerun shows it.

## Sessions

- After 300 tables a program still costs 35% more (3.4 s to 4.6 s on
  r-tidypolars). The R worker copies every session function into each
  request's scope, and tidypolars scans those per expression; profile what
  remains.
- `Session.establish` scans every accepted item on each binding, and
  `submit` reverses the accepted list twice: O(bindings) per submit. Track
  unestablished definitions directly.
- `Worker.send` appends to its pending list; use a queue.

## Integration suite

On Windows, `differential.exe` runs 190 s and sets the suite's critical
path; most of it is r-tidypolars translating each program. Conformance
takes 32 s on r-dplyr, 30 s on r-tidypolars and 8 s on python-polars. The
other limit is local links: without lld each executable that links DuckDB
takes about 100 s (`winget install LLVM.LLVM`). Removing DuckDB removes both
that and its static archives.

## Growth

`rupam-dev measure` checks and compiles each shape in `dev/shapes.ml` at 50
and 200 items, and the benchmark comment reports its growth; nothing fails
on it. Add the wide cases once the Talon readers land.
