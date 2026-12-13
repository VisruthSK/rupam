# Performance: what is left

Open work after the audit in [pull request 43](https://github.com/VisruthSK/rupam/pull/43).
Times are from a Windows laptop; compare growth, not absolute numbers.

## Measured

`rupam check`, `rupam fmt` and `rupam compile` grow linearly from 50 to 200
in independent tables, chained tables, pipeline stages, columns from one
`mutate`, chained `mutate`s and expression nesting. The benchmark comment
reports the growth of each shape, checked and compiled at 50 and 200 items.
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

Checking `h_i(x) := h_{i-1}(x) + 1.0` for i up to n takes 0.4 s at 50,
1.5 s at 150 and 4.3 s at 200; allocation grows as n³. Each call
instantiates the callee's scheme, including the at-most and join rules
between its internal shape and presence indices. Those copies stay reachable
from the caller's parameter and result, so `generalize_over` quantifies them:
h_i's scheme carries 3i + 4 indices.

The fix is constraint simplification at generalization: eliminate indices
that appear in neither the helper's type, its scope flag nor its
requirements, keeping what they imply about the rest. For joins this is
substitution, and the rule language already expresses the result:

- An index defined by exactly one rule `v = ⊔F` is replaced by `F` wherever
  it is an operand; `c ≥ v` becomes `Join { into = c; from = c :: F }`.
- An index with only lower bounds takes their join, its least solution.
- An index in a pending `Select` stays in the scheme.

The simplified scheme must accept exactly the calls the full one accepts.
Decided: this lands in alpha.3 with its proof, next to
`docs/theory/inference.md` and the Lean model. The other sections here are
not tied to a milestone.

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
on it. Add the wide cases once the Talon readers land, and the helper chain
once schemes are simplified.
