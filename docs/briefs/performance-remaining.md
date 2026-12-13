# Performance: what is left

Open work after the audit in [pull request 43](https://github.com/VisruthSK/rupam/pull/43).
Times are from a Windows laptop; compare growth, not absolute numbers.

## Measured

`rupam check`, `rupam fmt` and `rupam compile` grow linearly from 50 to 200
in independent tables, chained tables, pipeline stages, columns from one
`mutate`, chained `mutate`s, expression nesting and independent helpers.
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

The fix is to drop internal indices when generalizing and keep only the
relation between interface indices. `Join { into; from }` is not closed under
that elimination: removing `v` from `v = a ⊔ b` and `c = v ⊔ c` leaves
`a ⊔ b ≤ c`, which no rule expresses. Options:

1. Add a rule `Below { lower : index list; upper : index }` for `⊔ lower ≤
   upper`, and eliminate internal indices by substitution. Recommended:
   at-most constraints already have this meaning.
2. Settle internal indices to their least solution at generalization when
   they reach no interface index. Smaller, but it leaves chains that do reach
   one.

This is a change to the solver's constraint language, so it needs the
author's decision, and the Lean model of the solver must follow it.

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

## Scaling tests

The measurements above came from a script that generates programs at size
n and 4n. Make it a test: generate each shape at two sizes, check and
compile them in process, and fail when time grows more than eight times.
Add the wide cases once the Talon readers land.
