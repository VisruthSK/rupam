# Conformance

Each portable fixture runs the reference evaluator and both dialects; compare
values, schema, optionality, refinements, keys, row order, and diagnostic
categories. Fixtures supply concrete data and expected outcomes independently
of host behavior. Compare unordered tables as multisets of typed rows;
for sorted tables with ties, compare ordered tie blocks as multisets, and
for totally ordered tables compare the complete sequence. Integer and
structural results compare exactly. For finite floating numerical results,
use symmetric relative/absolute tolerances (`rtol = 1e-8`, `atol = 1e-12`
by default, fixture-specific when justified); no tolerance on categorical
results. Numerically unstable branch fixtures test documented permitted
outcomes, not false universal equality. Random and clock fixtures compare
using fixed effect inputs or same-target reproducibility, not cross-target
streams. Foreign fixtures run only in their declared dialect.

Test REPL/script agreement on the same lock, checking full data rather than
only preview rows. Test that Rupam refuses stale locks and that failed
relocking leaves previous proofs stale. Code-generation tests check that
standalone scripts perform no lock or snapshot verification and contain no
checks.

Reductions, windows and the library's helpers are also compared with the
reference on every short column of a few awkward values. These tests use no fixed
tolerance. Missingness compares exactly, and so does every function of a constant
column except `sum`, `prod` and `cumsum`. Any other number may differ by a bound
computed from the column, where n is the number of present values and u the unit
roundoff, 2^-53:

| Function | Bound |
| --- | --- |
| `mean` | `2 * u * sum(abs(x))` |
| `sd` | `2 * n * u * sum(abs(x))` |
| `var` | `4 * n * u * sum(x^2)` |
| `median` | `u * sum(abs(x))` |
| `sum` | `2 * n * u * sum(abs(x))` |
| `prod` | `2 * n * u * prod(abs(x))` |
| `cumsum`, `cummean` | `2 * n * u * sum(abs(x))` |
| `mad` | `8 * u * sum(abs(x))` |
| `center` | `4 * u * sum(abs(x))` |
| `scale` | `u * sum(abs(x)) / s + 2 * n * u * sum(abs(x))^2 / s^2` |
| `standardize` | `4 * u * sum(abs(x)) / s + 2 * n * u * sum(abs(x))^2 / s^2` |
| `rescale`, `percent_rank` | `8 * u` |

Here s is the standard deviation of the present values. A reduction used as a
window has the bound of the reduction, and everything else compares exactly. A
library definition that nothing compares fails the suite.

Generated pipelines have no fixed tolerance either. Other arithmetic on single
rows rounds alike everywhere, so only a reduction, a running total or a division
can bring in a difference. Polars multiplies by the reciprocal of a constant
divisor, which rounds twice. The test bounds each difference from the values that
the step read and carries the bound through the later steps. A column without one
compares exactly. When rows or groups of one step fail for different reasons, a session
may report any of the errors that some of the rows give in the reference.

`0.0` equals `-0.0` on every target, so both suites ignore the sign of a zero.

## Cases

The required cases are listed in [Conformance cases](cases.md), grouped by the
chapter each one tests. Each case is a fixture in `test/conformance`, which is
the only place it is written: the list is generated from the fixtures, and the
build fails when it is out of date. The file name is the case's name: two to five
lowercase words joined by hyphens that say what the case tests, such as
`left-join-missing-keys`.

## Additional implementation requirements

The cases are normative acceptance criteria, not results of
executed tests. The typed-core inference rules described in Types must be
specified as a minimal calculus and tested before implementing the full
standard library. Add concrete fixtures for the supported parameter annotations,
constraint solving and generalisation, policy capture and call instantiation.
Include negative cases and confirm that a proof derived from one target or
snapshot is never reused for a different one without valid shared evidence.

### Live viewer interaction

Open a table and edit a Rupam filter without submitting it. Compare the full result and logical schema against the identical REPL expression and target program on the same snapshot. Leave a trailing pipe, misspell a column and correct it. Keep the previous grid labelled until the correction succeeds. Deliver a late reply and verify it cannot overwrite current rows or diagnostics. Verify an effectful draft performs no write, scrolling performs no evaluation, and saving the filter adds the binding to the accepted source. Exercise completion while typing in a real terminal and check that horizontal cursor movement preserves all columns that already fit.

## Benchmarks

Every item of the
[Brown Benchmark for Table Types](https://github.com/brownplt/B2T2) is a
fixture. [The B2T2 datasheet](../b2t2.md) is generated from them and counts
the supported and pending items; `scripts/dev b2t2` runs them.
