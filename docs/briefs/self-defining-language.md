# A self-defining statistical language (experiment)

**Status:** Pilot and [fold primitive](#the-fold-primitive) built, and the
two checker gaps that blocked the row builtins closed. High
priority: step 10 of `0.0.0-alpha.3`, after the smaller
checker and alongside the Typed Core and kernel work, before the alpha.4
interface. If any part does not work (primitives that do not suffice, facts
a definition loses, native lowering that cannot be justified), stop and talk
to the author about how to make it work; do not fall back to special cases.

## Idea

Define statistical operations in Rupam itself, on a small, formally verified
set of Core primitives, instead of giving each operation its own typing,
evaluation and lowering declaration. Examples:
- `mean`, `standardize` and correlation;
- grouped transformations;
- eventually much of the graphics and modelling grammars.

The compiler then understands their definitions, with no special knowledge of
each function.

## Where it stands

- In Core, `sum`, `prod`, `min` and `max` are one reduction, `Fold`, with a combine
  function from a closed set. `mean` and `sd` are defined in
  `lib/library.rp`. `median`, `var`, `n_distinct`, `first` and `last` are
  still built in. Every backend prints the native operation for each one.
- `center`, `scale`, `standardize`, `rescale`, `positive`, `nonnegative`,
  `nonzero` and `ratio` are Rupam definitions in `lib/library.rp`. The checker
  has no rule for any of them.
- [Future](../spec/future.md) defers recursion as host functions without
  vectorisation, so a total, vectorised Core matches the current design. A
  recursive helper would lower to a host function, outside the total fragment.

## Consequences

- A new statistical operation needs no compiler change; extensions in 0.4.0
  become ordinary Rupam.
- Inference, refinements and requirements follow compositionally from the
  definitions, through principal types and refinement-carrying predicates.
- Verification reuses theorems about the Core primitives; the semantic kernel
  checks definitions, not a list of special cases.
- The standard library becomes a demanding test of the language's own
  expressiveness.

## Native operations

The author settled this on 2026-12-24. A named library definition carries its
native names for each host as data. The definition gives the types, facts,
requirements and meaning, and a backend only prints the name it is given. A
definition without native names lowers structurally.

The compiler does not recognise arbitrary expressions as native calls. A
program that writes `sum(x) / sum(some(x))` gets that code, not `mean`.

Differential tests check each mapping: the reference evaluator runs the
definition and the target runs the native operation. They always include
missing values, empty groups, a single row, columns and vectors beside the
random data, and each mapping states its numerical limit. A definition with no
native operation gets fixtures whose expected values are worked out
independently.

## A total Core

The portable Core could be total by construction: every accepted pure
computation terminates on finite, valid inputs. Iteration, reductions and
structural recursion stay available, and unrestricted recursion stays outside
the guaranteed fragment, as the spec already defers it. Totality strengthens
speculative evaluation (live previews), optimisation, verification and
reasoning about computations, without restricting ordinary data
transformation.

## Lessons from pull request 12

Pull request 12 split the checker into modules and declared each verb
once. The code is easier to follow, but not smaller. `lib/` grew from
13,590 lines at the start of that work to 14,076. New modules and their
interfaces cost lines. Moving code between modules saves nothing; only
removing per-operation special cases makes the compiler smaller.

Today each builtin is written out in up to eight places, roughly 200 match
arms in all (counted by constructor name):

| Place | What it holds per operation | Arms |
|---|---|---|
| `lib/prelude.ml` | name, flags such as `missing_is_value` and `positional` | 38 |
| `lib/builtins.ml` | signature and checker rule; special cases for `round` with digits, `floor_date` units, `pmin`/`pmax`, and the lambdas of `map`, `keep` and `fold` | 28 |
| `lib/dialect.ml` | how each reduction treats missing values | 3 |
| `lib/dplyr.ml`, `lib/polars.ml` | one lowering per operation and dialect | 28 + 28 |
| `lib/r_host.ml`, `lib/python_host.ml` | scalar lowering per host | 20 + 24 |
| `reference/reference.ml` | evaluation | 38 |
| `lib/runtime/*` | R and Python helpers some lowerings call | |

To cut this down, in order of payoff:

1. **One fold primitive for reductions.** Replace `Reduce of
   Prelude.reduction` with a fold that has an identity, a combine function
   and a presence rule. Then the reduction arms in every backend,
   `Dialect.reduction` and the presence rules in `Builtins.reduction` all
   disappear. Missing policy is already an implicit requirement
   (`Requirement`), so a definition in Rupam gets it without new machinery.
2. **Native lowering as data.** Where a definition has a host operation
   (`mean`, `sd`, `stats::cor`, `pl.corr`), attach the host names to the
   definition's name ([Native operations](#native-operations)). Do not keep
   one match arm per operation per backend. The backends then only print.
3. **Row builtins as definitions or typed externs.** Most of
   `Builtins.signature` is arithmetic, string and date functions with fixed
   types. Write each one once in Rupam: as a definition where Core suffices,
   otherwise as a typed external declaration whose per-host name is data.
   Then the special cases in `Builtins.apply` go too.
4. **The standardizers first.** Deleting `Builtins.standardize` (about 50
   lines) is the cheapest pilot for the whole approach.
5. **Derived verbs after typed table functions.** `count` is `summarize(n =
   n(), by = ...)`; `distinct` and `slice_head` are similar compositions. Once
   table functions are typed (`table-annotation-column-order`, which replaces
   `Template`), define such verbs in Rupam. Their arms in `Verbs`, `Dplyr` and
   `Polars` then disappear, and `Template` with them.

Report the result as lines removed from `lib/builtins.ml`, `lib/dialect.ml`,
the four backend files, `lib/prelude.ml` and `reference/reference.ml`,
against the lines of Rupam definitions added.

## First results

`lib/library.rp` replaces `Builtins.standardize` and the safe helpers in
`Infer`. Adding a function there needs no other change to the compiler.

### Precision

`test/unit/library_test.ml` records the types. All eight library functions
derive the types and facts the handwritten rules gave: `positive(i)` is still
known to be at least 1, and `ratio` proves its own divisor nonzero, so the
switch that turned domain checks off inside these helpers is gone.

Three reductions and row functions were also written as definitions, to see
what they lose:

| Definition | Compared with the built-in rule |
|---|---|
| `mean(x)` as `sum(x) / sum(some(x))` | Same type everywhere tried: `Float` in a group, `Float?` without `by =` or on optional input |
| `abs(x)` as `if (x < 0) -x else x` | Same type and the same `0..` fact on a required column. Rejected then on an optional column and on a vector |
| `pmin(a, b)` as `if (a < b) a else b` | Same type on a required column, and also accepts text and dates. It branches the same way as `abs`, so it has the same two gaps |

The spec says a function of scalar operations lifts over vectors and that
`match?` propagates `None`, so both gaps were in the checker. Both are now
closed (`branching-helper-over-vector`, `match-on-helper-parameter`): `if`,
comparisons, `and`, `or`, `not` and `coalesce` lift over vectors, and `match?`
carries its subject's presence into the result. `match` and `match?` also lift
over vectors, alone or with several subjects (`match-over-vector`,
`match-several-vectors`). A vector of tuples, records or variants cannot be
taken apart by a pattern yet; `map` with a `match` inside does that.

A definition of `mad` as `median(abs(x - median(x)))` works on columns and on
complete vectors.

### Cost

Measured with `rupam-dev measure` on one Linux machine, release build. The
timings are noisy; allocation is not.

| Checking 64 calls | Handwritten, words | Defined in Rupam, words |
|---|---|---|
| `mean(y)`, a control | 116,776 | 116,776 |
| `nonzero(y)` | 701,157 | 443,883 |
| `standardize(y)` | 874,214 | 619,446 |

Checking the whole library takes about 0.24 ms, once per process. A call
instantiates the checked definition and never checks it again.

### Generated code

For the same program, the R from both versions has the same shape, except that
the guard now sits on the divisor. `divide_by_nonzero` in
`formal/Rupam/Library.lean` proves the two forms equal. Getting there needed
two general improvements in `Lower`, which user helpers share: a conversion
from a type to itself emits nothing, and nested element-wise operations over a
vector become one loop.

### Compiler code

The compiler's OCaml, `.mli` and dune files shrank by 23 lines (126 added, 149
removed) and the library is 26 lines of Rupam. Eight functions are too few to
pay for much. The reductions and row builtins hold most of the arms counted
above.

## The fold primitive

The author settled these on 2026-12-22:

1. A fold has a combine function alone, and `None` is its identity. The
   presence rule follows (`reduceSkip_isSome`).
2. `median`, `quantile` and `n_distinct` stay externs.
3. `var` stays an extern, and `sd(x)` is `sqrt(var(x))`.
4. A reduction is present beside the vector it reads
   (`reduction-beside-its-vector`). It stays optional beside a different
   vector, which may be the only empty one (`reduction-beside-another-vector`).
5. Definitions must not slow the compiler or the generated code.
6. The combine functions are a closed set (`Prelude.combine`: add, multiply,
   least, greatest, or and and), and the fold is internal. It has no surface syntax, and
   messages and user documentation do not mention it.

Each combine function is associative, as `reduceSkip_append` requires, and has a
native operation on every target. An arbitrary function would have neither
guarantee. Float addition and multiplication are associative only up to
rounding. `reduce(xs, init, f)` remains the general fold over a vector.

### Definitions with a native operation

`mean` and `sd` stay single nodes in Core, both built with one constructor,
`Prelude.Defined`, which holds a `Definition.t`. That record names the native
operation of each host and what the host needs around it: what R gives for no
values, the options Polars takes, and the fewest values Python accepts. The
checker reads three facts from each definition in `lib/library.rp` once per
process: the result type, whether one value is enough for a result, and
whether it counts `Bool` values. The reference evaluator runs the definitions.
Two alternatives cost more:

- Expanding `mean` to a sum over a count at each call would leave every
  backend to recognise the quotient again.
- Instantiating the definition's type at each call made 64 calls of `mean`
  allocate 65% more. Reading it once brought them back to the handwritten
  rule's cost (116,036 words against 115,503).

### Generated code

For columns the output is unchanged. For vectors, `x - median(x)` used to
compute the median again for every element. A reduction now runs once, before
the loop. On 4,000 elements the exported Python went from 2.0 s to 0.2 s,
including interpreter startup. Python also no longer filters `None` out of a
vector that cannot hold it.

### Compiler code

This step made the compiler larger. Most of the new code is the presence rule
for vectors (`Terms.beside`) and moving reductions out of loops. The brief
expected the backends' reduction arms to disappear. They stay, because each
one names a native operation.

## Row functions

Most row functions have the same name in R, Python and Polars as in Rupam, so
one arm in each backend prints the declared name (`Prelude.row_name`), where
each function used to have its own arm. `years(n)` is now
`months(n * 12)` in the library. This removed 38 lines net, counting the
library, and left the generated code unchanged apart from where `years`
multiplies.

`abs`, `sign`, `pmin` and `pmax` could be definitions now that
`branching-helper-over-vector` and `match-on-helper-parameter` pass, but each
backend would still name the native operation, so moving them would delete only
a signature and an evaluation rule. The functions that remain differ between
hosts in more than their name, such as `round`, `str_length` and `wday`.

## Adding a function

`mad` was in the specification and not built. It is now one line of
`lib/library.rp`, with no change to the compiler, and works on columns, groups
and vectors on every target.

`percent_rank` is the second: `(rank(x, ties = min) - 1) / nonzero(sum(some(x)) - 1)`.
The definition gives the `None` for a group of one, the count of present rows under
`skip`, and the missing group under `keep`, each without a rule of its own.

`any` and `all` could not be definitions. Under `missing = keep` they use
three-valued logic (`any` is `TRUE` when a present value is `TRUE`, even beside
a missing one), and a definition cannot read the policy it runs under. The author
approved `or` and `and` as combine functions for them on 2026-12-22. They differ
from the other four in two ways, and `Prelude.reads_missing` marks both: their
identity is `FALSE` or `TRUE` rather than `None`, and under `keep` they read the
missing values themselves. `kleene_assoc` and `reduceKeep_append` prove that they
can still be computed in parts.

Testing definitions over vectors turned up wrong results that the property
tests had missed, because the generator never applied an operation to a vector.
It now does.

## Plan

Classification of the standard library, from the trials of 2026-12-24. The author
settled it on 2026-12-25, with `cumsum` a primitive for now:

| Class | Operations |
|---|---|
| Primitive | `sum`, `prod`, `min`, `max`, `any`, `all`, `n`, `first`, `last`, `cumsum`, `lag`, `lead`, `row_number`, `rank`, `floor`, `round`, `some`, `coalesce`, conversions, `days`, `months`, `map`, `keep`, `reduce`, and the verbs not listed below |
| Typed external | `median`, `quantile`, `n_distinct`, `var`, `sqrt`, `exp`, the logarithms, `round` with digits, date fields, text functions, parsers, `length`, `rev`, `sort`, `unique`, `seq` |
| Definition with native names | `mean`, `sd`; candidates `abs`, `sign`, `pmin`, `pmax`, `ceiling`, `trunc`, `floor_date` |
| Definition | `mad`, `percent_rank`, `center`, `scale`, `standardize`, `rescale`, `years`, `positive`, `nonnegative`, `nonzero`, `ratio`; candidates `cummean`, `count`, `slice_min`, `slice_max` and grouped `slice_head` |

`median`, `quantile`, `n_distinct` and `var` stay built in. This was settled on
2026-12-22 and confirmed on 2026-12-24.

Stages, each its own pull request:

1. The mechanism, with `mean` and `sd`. No change to types or diagnostics. The only
   change to generated code is the [constant-column](#constant-columns) repair on
   Polars. Built.
2. The row functions that can be definitions. Generated code must stay the same or
   get shorter, and checking must not get slower.
3. The remaining built-in functions as typed externals.
4. Derived verbs, after typed table functions forward a missing policy given at
   the call.

### Settled decisions

The author settled these on 2026-12-25:

1. **The primitive set** is the table above. `cumsum` stays a primitive for now.
2. **An external is declared as typed OCaml data**, as `Definition.t` is.
3. **Verbs as definitions** wait for the last stage. They need keys of any number
   and a policy that passes through the call.
4. **The divisor of `mean`.** The definition divides by a count that cannot be
   zero where the result is present. The checker learns that fact, so a user's own
   copy of `mean` needs no check that `mean` does not. Not built yet; it gets its
   own pull request.
5. **A constant column.** `var` and `sd` read `x - x.min()` on Polars, and `mean`
   stays inside the range of its values on Polars and in Python. See below.

### Constant columns

The author settled on 2026-12-24 that the reference evaluator is exact here:
`mean` of equal values is that value, and `var` and `sd` are zero, with no
tolerance and no rounding of the result.

A sum divided by a count cannot do that. Three copies of `0.1` give
`0.10000000000000002`, and a correctly rounded sum still misses for about 6% of
the constants tried. The definition of `mean` therefore adds the mean of what
is left over, as R does. The reference computes `var` and `cummean` from the same
corrected mean. The other reductions and definitions start from a value in the
column, a difference of two of them, or an integer count, so they were exact
already.

R's `mean`, `var` and `sd` are exact as well, and so are `variance` and `stdev` in
Python's `statistics`. `statistics.fmean` missed 54 of 590 constant vectors. Polars
2.2.0 rounds `mean`, and its `var` and `std` miss zero in two places:

- **A whole column.** Plain `var` and `std` can miss zero: `0.1` three times gives
  `2.9e-34` and `1.7e-17`. The result depends on the number of threads Polars
  uses. Of 177 constant columns (59 constants, 3, 6 and 50 rows each), `std` was
  not zero for 42 with one or two threads, 48 with 4, 35 with 8 and 17 with 20.
- **A group, inside a larger expression.** `std` is about `1e-17` when the
  expression under `over` does more than call `std`, at every number of threads
  tried. Plain grouped `var` and `std` gave zero for every constant tried, which
  is why a session showed a spread of `0.0` beside a `standardize` of `-0.816`.

Test a change here with `POLARS_MAX_THREADS` at 1 and 4 as well as the default. With
20 threads the constants in the fixtures happen to come out exact.

The author chose the first of two repairs on 2026-12-25. Each gave `None` for every
constant tried, and each makes the generated code longer. Only the first repairs
`var` and `sd` themselves. With it, all 177 columns gave zero at 1, 2, 4, 8 and 20
threads. Polars was timed on 1,000,000 rows in 20,000 groups and dplyr on 60,000
rows in 4,000 groups. "Before" is without a repair:

| Repair | Generated code that changes | Polars, 119 ms before | dplyr, 5.26 s before |
|---|---|---|---|
| Polars computes `var` and `sd` of `x - x.min()` | every `var` and `sd` on the two Polars targets | 92 ms | unchanged |
| `scale` and `standardize` return `None` unless `max(x) != min(x)` | every `scale` and `standardize`, on every target | 67 ms | 6.75 s |

The first also corrects `sd(x) == 0` and a standardization that a user writes.

By group, the shift stops Polars from using its fast path: 5,000,000 rows in 100,000
groups took 218 ms against 58 ms for plain `std`. No cheaper form tried stays within
the `1e-8` limit for large, close values. A test for equal values still misses it by
as much as plain `std`, and so does a mean of squares. Shifting in a separate step
before the grouping is about a quarter faster, but it needs a column of its own.

The author asked on 2026-12-25 for `mean` to be exact and fast on every target. A
mean never lies outside the range of its values, so a rounded one is moved back into
it. `Definition.exact` states which rule a definition follows, and each host spells
it:

| Host | `mean(x)` |
|---|---|
| python-polars, a column | `x.mean().clip(x.min(), x.max())` |
| r-tidypolars, a column | `if_else(max(x) == min(x), min(x), mean(x))`, since tidypolars translates neither `pmin` nor `pmax` |
| Python, a vector | `min(max(fmean(x), min(x)), max(x))` |
| R | `mean(x)`, which is exact |

For columns that are not constant, the last digits are those of the host's own
`mean`. Adding the mean of what is left over, as the definition does, is as exact but
slower. Milliseconds in Polars, for the same 5,000,000 rows:

| Threads | Form | Whole | By group | Window |
|---|---|---|---|---|
| 20 | `mean()` | 2 | 55 | 70 |
| 20 | clipped | 2 | 44 | 44 |
| 20 | corrected | 6 | 214 | 183 |
| 4 | `mean()` | 4 | 309 | 548 |
| 4 | clipped | 8 | 369 | 543 |
| 4 | corrected | 19 | 1272 | 1130 |

Through tidypolars by group, the equality test took 220 ms, `mean` 230 ms and the
corrected form 1410 ms.

A sum that overflows would be clipped to the greatest value, so a checked session on
Polars tests the sum itself.

Subtracting the minimum changes the last digits for other columns, usually for
the better. The table gives the largest relative error of `sd` over 60 random
columns of 50 values, against exact rational arithmetic, measured with 20 threads.
"Grouped" is `std` inside a larger expression under `over`:

| Column | Plain Polars, whole | Plain Polars, grouped | Less the minimum, either | Reference |
|---|---|---|---|---|
| Normal, mean 0 | 2e-16 | 2e-16 | 2e-16 | 2e-16 |
| Tenths from 0 to 100 | 2e-16 | 2e-16 | 3e-16 | 2e-16 |
| Sizes from 1e-10 to 1e10 | 2e-16 | 2e-16 | 5e-16 | 2e-16 |
| Around 1e150 | 2e-16 | 2e-16 | 3e-16 | 2e-16 |
| Whole numbers below 100 | 1e-16 | 1e-16 | 1e-16 | 1e-16 |
| Whole numbers over the full Int range | 2e-16 | 2e-16 | 2e-16 | 2e-16 |
| 1e9 plus normal | 3e-8 | 2e-14 | 2e-16 | 2e-16 |
| Whole numbers near 2^53 | 1e-3 | 2e-5 | 2e-16 | 2e-16 |
| 1e15 plus a digit | 1e-2 | 3e-3 | 2e-16 | 2e-16 |

- **Beyond the limit before:** the last three rows of plain `std` on a whole
  column miss the `1e-8` limit, and so do the last two by group.
- **Very large and very small values:** values near `1e308` overflow in both forms,
  which a session reports. A spread near `1e-170` underflows to zero in both
  forms and in the reference.
- **NaN and infinities:** a Rupam column holds neither. Reading turns NaN into
  `None` and rejects infinity. Both forms give NaN for a column with either.
- **Integers:** the generated code converts them to Float before `std`, and that
  stays.
- **Missing values:** both forms ignore them, and give missing under two present
  values.

The reference had the same error for `1e15` plus a digit (`3e-4`), because the mean
itself has to round. It now subtracts the mean of the deviations as well.

## Questions to answer first

1. Which primitives suffice? Likely candidates: pointwise maps, folds over a
   domain with an identity, grouping as a domain partition, ordering, and
   joins. Check that `mean`, `var`, quantiles, `lag`, `pivot_wider` and a
   correlation are all definable with them.
2. Can a definition keep the facts the checker currently gets from a
   dedicated rule? For example, `mean` of a present column is present when
   rows exist (pull request 9). If not, the refinement domain needs
   strengthening, not an escape hatch.
3. What does it cost? Checking time per definition, and the generated code's
   readability and speed against the hand-written lowerings, measured with
   `foil`.

## Done (for the experiment)

The main open question is whether inference stays precise automatically at
interactive latency. Test that first, before committing to the architecture.

- **Semantic derivation:** library operations have no handwritten typing
  rules; their types, facts and requirements are derived from their
  definitions.
- **Precision:** derived inference keeps every guarantee the current checker
  gives, shown by expect tests on 10 standard-library operations.
- **Extensibility:** a new operation and its verified properties can be added
  without modifying the compiler.
- **Performance:** inferred summaries of definitions are cached against their
  exact dependencies, so interactive checking never re-analyses a whole
  definition, measured against today's checking latency.
- **Native lowering:** each operation with native names lowers to the native
  call on every target, and the differential tests show it agrees with its
  definition within the declared numerical limits.
- **Compiler code removed:** report how many lines of compiler code
  disappear, not only how many library functions move into Rupam. Success
  means the compiler becomes a small, verified engine for interpreting
  statistical definitions, with the statistical knowledge in the library.
- A short report recommends adopting, adapting or dropping each of the three
  ideas.
