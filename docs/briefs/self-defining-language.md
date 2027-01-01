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

### Native code beside the definition

The author settled this on 2026-12-31, for 0.4.0. A package author writes plain
Rupam and no OCaml. An optional line under a definition gives the native code for
one target, for example `native r = stats::plogis(x)`. The standard library
should be able to move to the same form later. The exact syntax is open, and none
of it is built in alpha.3.

Until then the table in `lib/function.ml` holds only data that such a line could
say. These entries need more than one expression for each target:

- **`str_starts`, `str_ends` and `str_detect`** build a pattern from a literal
  argument. A line would need a way to say "this argument, escaped, with `^`
  before it", or two lines, one for a literal and one for any other value.
- **`unique`** hashes its elements in Python, which vectors and records do not
  allow. It needs one line for elements that can be hashed and one for the rest.
- **`round`, `trunc` and `ceiling`** have a second Python form without `float(...)`
  for a result that is turned into an `Int` at once. Leaving it out would only
  make the code longer.
- **The mark that an R function takes a whole vector.** A line could say it, or R
  code could treat every function from `base` as one that does.
- **What an external promises:** its domain, its range and whether it can
  overflow. A definition has these from its body.

### Verbs keep their name

The author settled this on 2026-12-31. A verb that is defined in Rupam and has
native code keeps its name in Core, with its definition and its arguments, as a
function does. The checker and the reference evaluator use the definition, and
the printers use the native code. The form is general: a package's function on
tables with a native line will fit it. A function on tables without native code is
still put in place where it is called, as `count` and `rename` are.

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

## The complete list

The author committed on 2026-12-25 to defining the whole library in Rupam, without
exception. This list covers all 105 built-in functions and verbs of 2026-12-26. It leaves
out operators, conversions, readers, `print` and `write_parquet`.

- **Now:** a definition works today.
- **Blocked:** a definition exists, and one named thing in the language or checker stands in
  its way.
- **Primitive:** nothing to write it with, or no definition as accurate as the native
  function. The definition is the meaning, so it must not be the less accurate of the two.

| | Now | Blocked | Primitive | Total |
|---|---|---|---|---|
| Row functions | 22 | 17 | 13 | 52 |
| Reductions | 5 | 6 | 4 | 15 |
| Windows | 6 | 2 | 3 | 11 |
| Verbs | 0 | 16 | 11 | 27 |
| **Total** | **33** | **41** | **31** | **105** |

Of the 33, 13 are in `lib/library.rp` already. A definition keeps its native code, so
neither speed nor a native name counts as a reason. "Tested" means that the definition gave
the built-in's result on the reference evaluator and every target, on a few values each.
That does not show accuracy. Each needs a stated bound and has to pass
`scripts/dev definitions` over large, small and awkward values before it replaces a built-in.
If it proves less accurate than the native function, it becomes a primitive here.

### What the language lacks

The first column is what would unblock the functions beside it. The three rows marked
"Checker" change no syntax. Each of the others is a [choice for the author](#choices-for-the-author).

| Missing | Blocks |
|---|---|
| A table function that takes any number of names and passes on the missing policy of its call | `rename`, `count`, `distinct`, `slice_head`, `slice_min`, `slice_max`, five joins, `expand`, `complete` (13) |
| Reading a String's characters | `str_length`, `str_trim`, `str_starts`, `str_ends`, `parse_int`, `parse_date` (6) |
| An expression that fails, or warns, with a message | `parse_int`, `parse_bool`, `parse_date`, `validate` (4) |
| Reading the missing policy a definition runs under | `any`, `all`, `n_distinct` (3) |
| `Time - Time`, or a Time as a number of seconds | `hour`, `minute`, `second` (3) |
| Repeating over columns or levels, with a column named from each | `pivot_longer`, `pivot_wider` (2) |
| Adding an element to a vector | `map`, `keep` (2) |
| A single value read as a column, as in `sum(1)` | `n`, `row_number` (2) |
| Picking the value at one row when its type has no order | `first`, `last` (2) |
| Checker: `if` with a vector in one branch and a single value in the other | `pmin`, `pmax` (2) |
| A shift by a negative offset | `lead` (1) |
| A parameter evaluated only where it is used | `coalesce` (1) |
| Checker: `x - x % 1` is whole | `floor` (1) |
| Checker: some element has every rank up to the length | `sort` (1) |

`parse_int` and `parse_date` need two of these. Adding an element to a vector would trade
two primitives for one, so it saves a single primitive.

### Choices for the author

The author answered on 2026-12-30:

- **1 to 3:** accepted. These are the parameter pack, written `...keys`, `characters(s)` and
  `assert(condition, message)`. `assert` stays simple for now. It should be able to grow into
  richer checks, also about types, without breaking programs.
- **4 to 11:** the recommendations are accepted.
- **7 and the rest:** the primitives that they leave are not the end point.
  [The primitives that remain](#the-primitives-that-remain) says what each would need.
- **12:** `seq` takes a range: `seq(0.0..0.3, by = 0.1)`. `..` includes the end when a step reaches
  it up to `1e-10` steps, `..<` leaves it out, and a negative `by` starts at the upper end.
  `seq(from, to, by)` goes. A definition reads the ends through a parameter of the type `Range`,
  as `steps.from`, `steps.to`, `steps.open_from` and `steps.open_to`.
  `seq(0.0..<0.3, by = -0.1)` is `[0.2, 0.1, 0.0]`.
- **10:** replaced by a column read by position.

Each gap below has two or three forms, shown on a function from the library.

#### 1. Verbs that take any number of names, and pass on the policy

Blocks 13 functions. Today `count1(t, keys) := t |> summarize(n := n(), by = keys)` works when
called as `count1([region, year])`. It cannot be called as `count(region, year)`, and
`missing = skip` in the call has no effect. A helper over columns does take the policy of its
call.

**A. A parameter that gathers the rest,** written with three dots, as the rest of a row type or a
pattern is. `..` is only for ranges. A bare `...` is followed by a comma or a closing bracket and
a pack by its name, so the grammar tells them apart.

```text
count(t, ...keys) := t |> summarize(n := n(), by = keys)
distinct(t, ...keys) := t |> summarize(by = keys)

sales |> count(region, year, missing = skip)
```

**B. A list parameter, and the call writes the brackets.** No new syntax, but every existing
`count(region, year)` changes.

```text
count(t, keys) := t |> summarize(n := n(), by = keys)

sales |> count([region, year], missing = skip)
```

**C. A list parameter, and a call may leave out the brackets of the last one.** The definition is
B's and the call is A's. A call with one argument too many is then no longer an error for any
function whose last parameter is a list.

- **Checker:** all three need the policy of the call to reach the body, as it does for
  helpers over columns. A also needs the parameter in the grammar and in the function's type.
  C needs a rule for every call.
- **Core:** nothing. A table function is expanded where it is called.
- **Recommendation: A.** The definition shows that it takes any number of names, and no
  existing program changes. `rename` also needs "every other column, in its place", which
  none of the three gives.

#### 2. The characters of a String

Blocks 6 functions.

**A. One function, `characters(s)`, that gives a vector of one-character Strings.**

```text
str_length(s) := length(characters(s))

str_starts(s, start) := {
  letters := characters(s)
  wanted := characters(start)
  length(letters) >= length(wanted) and
    all(map(1..length(wanted), fn(k) letters[k] == wanted[k]))
}
```

**B. `str_sub(s, from, to)`, which the specification has and nobody built.** `str_length` stays a
primitive beside it.

```text
str_starts(s, start) := str_sub(s, 1, str_length(start)) == start
```

**C. `code_points(s)`, a vector of Ints.** Digits become arithmetic, but text then compares as
numbers, and no function turns the numbers back into text.

```text
str_length(s) := length(code_points(s))
digit(code) := if (48 <= code <= 57) code - 48 else None
```

- **Checker:** one signature in each case.
- **Core:** one primitive for A or C, two for B. The generated code does not change, since
  every function keeps its native name. `characters` on a column gives a vector in each row,
  which waits for nested cells; until then the checker refuses it there.
- **Recommendation: A.** One primitive defines all six, and `str_sub` as well:
  `reduce(characters(s)[from..to], "", fn(text, letter) "{text}{letter}")`.

#### 3. An expression that fails with a message

Blocks 4 functions, `validate` among them. `parse_int_or_none` is assumed below.

**A. `fail(message)`, which has any type.**

```text
parse_int(s) := match parse_int_or_none(s) {
  None => fail("{s} is not a whole number"),
  n => n
}
```

**B. `assert(condition, message)` in a block.** After it, the checker knows that the condition
holds, so `n` is present here.

```text
parse_int(s) := {
  n := parse_int_or_none(s)
  assert(some(n), "{s} is not a whole number")
  n
}
```

**C. A result that says whether it failed.** Every program that parses must then take it apart.

```text
type Parsed<a> = Value(a) | Bad(String)
parse_int(s) := match parse_int_or_none(s) { None => Bad(s), n => Value(n) }
```

- **Checker:** A needs a type that fits everywhere, and care that `fail` runs only for the rows
  that reach it. B needs the facts of a condition to hold for the rest of a block, which `if`
  gives its branch already. C needs nothing new.
- **Core:** one node for A or B. C needs none.
- **The diagnostic under B:** a failed `assert` in a user's function would be a new error,
  `assertion-failed`. The entry of a library function names the error that its own `assert`
  reports, so `parse_int` still reports `parse-failure`.
- **A bad constant under B:** `parse_int("7x")` is a static error today, because the checker reads
  the text itself. That reader stays, named in the function's entry. To find a failed `assert` on
  constants in any function, the checker would have to run definitions, which it does not do now.
  A user's own parser therefore fails only when it runs.
- **In a target program under B:** the code for `parse_int` stays as it is, since the native call
  comes from the template: `int(element)` in Python and `as.numeric(element)` in R. On bad text
  Python stops with its own error, and R gives a missing value with a warning, as they do today. In
  a user's own function the `assert` is erased, so a value that fails it flows on.
- **In a target program under A:** `fail` is part of the program's meaning, so it would have to stay.
- **A warning,** which `validate` also needs, would be B with a second name, such as
  `warn_unless(condition, message)`.
- **Recommendation: B.** It follows the rule that target programs run no checks, and it gives the
  checker a fact. `assert_key` could later be an `assert` too.

#### 4. The missing policy a definition runs under

Blocks `any`, `all` and `n_distinct`. `any` must give `TRUE` for `[TRUE, None]` under `keep`, and
must tell `[FALSE, None]` under `keep`, which is `None`, from the same under `skip`, which is
`FALSE`.

**A. `unknown(x)`:** `TRUE` when `x` has a missing value and the policy is `keep`.

```text
any(x) := {
  found := coalesce(max(x, missing = skip), FALSE)
  if (found) TRUE else if (unknown(x)) None else FALSE
}
n_distinct(x) := coalesce(max(rank(x, ties = dense, missing = skip), missing = skip), 0) +
  (if (unknown(x)) 1 else 0)
```

**B. The policy as a value:** `match policy { keep => ..., skip => ..., error => ... }`.

**C. Leave the three as they are.** `any` and `all` are already the fold with `or` and `and`.

- **Cost:** A is one reduction in Core. B lets any definition behave differently under each
  policy, so a reader can no longer rely on what `skip` means.
- **Recommendation: A.**

#### 5. A Time as a number

Blocks `hour`, `minute` and `second`. Two dates subtract to an Int of days.

- **A. Two times subtract to an Int of seconds:**
  `hour(t) := Int(floor((t - t"00:00:00") / 3600))`
- **B. A function:** `hour(t) := Int(floor(seconds_since_midnight(t) / 3600))`
- **Cost:** one rule for subtraction and one primitive in Core, or one primitive.
- **Recommendation: A.** It matches dates. `Time` is in whole seconds, so nothing is lost.

#### 6. Repeating over columns or levels

Blocks `pivot_longer` and `pivot_wider`.

- **A. `across` over a list of levels,** with the name template it has for columns:

  ```text
  pivot_wider(t, names_from, values_from, levels, ids) := t |> summarize(
    across(levels, fn(level) max(if (names_from == level) values_from else None, missing = skip),
      names = "{level}"),
    by = ids)
  ```

- **B. A loop for tables,** `for (level in levels) ...`, that builds columns.
- **C. Leave the two as primitives.**
- **Cost:** A extends one existing form. B is a new kind of expression whose result type depends
  on its list.
- **Recommendation: A** for `pivot_wider`. `pivot_longer` needs a `bind_rows` over a selection,
  which A does not give, so it stays a primitive until table types are settled.

#### 7. Adding an element to a vector

Blocks `map` and `keep`.

- **A. `append(xs, x)`:** `map(xs, f) := reduce(xs, [], fn(done, v) append(done, f(v)))`
- **B. Leave `map` and `keep` as primitives.**
- **Recommendation: B.** A trades two primitives for one. It also hides that `map` treats each
  element alone, which proofs and vectorised code both use.

#### 8. A single value read as a column

Blocks `n` and `row_number`.

- **A. A reduction accepts a single value inside a table:** `n() := coalesce(sum(1), 0)`. Then
  `sum(rate)`, where `rate` is one number by mistake, multiplies by the number of rows and says
  nothing.
- **B. `each(value)`, a column that repeats a value:** `n() := coalesce(sum(each(1)), 0)` and
  `row_number() := cumsum(each(1))`
- **Cost:** A is a rule in the checker. B is one primitive that replaces two.
- **Recommendation: B.**

#### 9. The value at one row, without an order

Blocks `first` and `last` for enums that have no order.

- **A. Indexing a column by position:** `first(x) := x[1]` and `last(x) := x[end]`, under the
  policy and the order that both need today.
- **B. Leave both as primitives.**
- **Recommendation: A.** The specification already uses `x[1]` on a column.

#### 10. A shift the other way

Blocks `lead`.

- **A. `lag` takes a negative offset:** `lead(x, n) := lag(x, -n)`
- **B. Core has one `shift`,** and both are defined with it. Programs still cannot write a negative
  offset.
- **Recommendation: B.**

#### 11. A fallback evaluated only where needed

Blocks `coalesce`.

- **A. A parameter marked as evaluated where it is used:**
  `coalesce(x, lazy y) := match x { None => y, v => v }`
- **B. Count `coalesce` as the operator it is.** The specification calls `a ?? b` and
  `coalesce(a, b)` one operation, and operators are outside this list.
- **Recommendation: B.**

#### 12. The last value of `seq`

`seq(0.0, 0.3, 0.1)` gives three values in the reference evaluator and four in R, because
`0.3 / 0.1` is just under 3 in Float arithmetic.

- **A. Follow R,** which adds a tolerance of `1e-10` steps before rounding down.
- **B. Follow the exact arithmetic,** and change the generated R.
- **Recommendation: A.** Someone who writes `seq(0.0, 0.3, 0.1)` expects 0.3.

### The primitives that remain

The author asked on 2026-12-30 what the language would need to define the rest, and answered the
same day. None of the code below has run.

#### A. A column read by position: `lag`, `lead` and `cumsum`

`x[1]` and `x[end]` on a column are accepted. If the position may also depend on the row, and a
range of positions gives a vector, the windows need no primitive:

```text
lag(x, rows, default) := if (row_number() > rows) x[row_number() - rows] else default
lead(x, rows, default) := if (row_number() + rows <= n()) x[row_number() + rows] else default
cumsum(x) := if (some(x)) sum(x[1..row_number()]) else None
cummean(x) := if (some(x)) mean(x[1..row_number()]) else None
first(x) := {
  place := min(if (some(x)) 1..length(x) else None) ?? 1
  if (length(x) > 0) x[place] else None
}
```

- **Checker:** `x[...]` on a column reads other rows, so it needs the order that `lag` needs now.
- **Core:** one indexed read, one reduction over the rows so far, and one node for a window function
  that the library defines. They replace the shift and the running total.
- **Missing values:** `x[i]` is plain indexing. It never skips a missing value, and it neither takes
  nor inherits a missing policy. `first` and `last` do have one. `min` follows the
  policy of the call, so the place is the first present value under `skip`, and the first value
  under `keep`.
- **Ranges:** a column takes only `x[1..row_number()]`.
- **A position from data,** as in `x[j]`, is an error for now.
- **Generated code:** unchanged for these functions, which keep their native names. A user's own
  `x[row_number() - 1]` becomes `lag(x, n = 1)` in R and `x.shift(1)` in Polars.
- **Cost:** the reference evaluator takes time that grows with the square of the rows.
- **Accepted** on 2026-12-30, and its form in Core on 2027-01-01. `row_number()` needs a total order,
  which `lag` and `lead` take.
- **Vectors:** `lag` and `lead` also take a plain vector, shifted by its own order, as `cumsum` does.
  There the position is the element's own.
- **The count:** `n` stays a constant, but a helper may pass its own parameter on, as a constant
  parameter does for a regex.
- **`rank` stays built in.** A definition that reads `x[1..n()]` would need an order, and `rank`
  needs none today.
- **Later:** a function such as `sum`, whose result does not depend on the order, could discharge
  that requirement. This may be too hard, so it is only noted here.

#### B. Building a vector from another: `map` and `keep`

- **No `for`.** Rupam is a functional language, so `map` is the core operation, with `reduce`. It
  stays a primitive.
- **`keep` on `map`:** accepted, with `flatten`, a new function that joins the vectors in a vector:

```text
keep(xs, f) := xs
  |> map(fn(x) if (f(x)) [x] else [])
  |> flatten()
```

- **Style:** a definition is written as a pipeline wherever a value goes through steps.

#### C. Every other column: `rename`

```text
rename(t, ...names) := t |> select(..., ...names)
```

- **Accepted:** `...` in `select` stands for every other column.
- **Accepted:** with `...`, a column renamed by `:=` stays where it was, so this is the same function
  as today's `rename`, also for a renamed key. A `select` without `...` keeps the written order.

#### D. A table for each column: `pivot_longer`

```text
pivot_longer(t, cols, names_to, values_to) :=
  bind_rows(map(cols, fn(column)
    t |> select(-cols, names_to := name(column), values_to := column)))
```

- **Accepted, last.** One table for each column, stacked.
- **Checker:** a vector of tables of one type, `name(column)`, and an output whose name is a
  parameter.
- **Core:** a `bind_rows` over a vector of tables whose length is known when checking.

#### E. What stays built in

- **`sum`, `prod`, `min` and `max`:** they are one form in Core, and it is the one the proofs are
  about.
- **`slice_sample`:** a definition would need a `random` primitive in its place.
- **`assert_key`:** revisit it with the larger form of `assert`.

#### F. The rest

| Primitive | Why nothing defines it |
|---|---|
| `reduce` | The one way to repeat a step |
| `str_to_lower`, `str_to_upper` | Unicode's tables of case are data that the language does not hold |
| `str_detect` | A regex has no parts to read. The plain-text pattern can be a definition once `characters` exists |
| `absolute` | It reads where the project is |
| `days`, `months` | They are the constructors of their types |
| `filter`, `mutate`, `select`, `arrange`, `summarize`, `left_join`, `bind_rows` | The base that the other verbs are written in |
| `pull`, `lookup` | The two ways out of a table |

### Row functions

| Function | Class | Definition or reason |
|---|---|---|
| `abs(x)` | Now, tested | `if (x < 0) -x else x` |
| `sign(x)` | Now, tested | `if (x > 0) 1 else if (x < 0) -1 else 0` |
| `floor(x)` | Blocked, tested | `x - x % 1.0`. `Int(floor(x))` needs to know that the result is whole |
| `ceiling(x)` | Now, tested | `-floor(-x)` |
| `trunc(x)` | Now, tested | `if (x < 0) -floor(-x) else floor(x)` |
| `round(x)` | Now, tested | `floor` and a comparison of `x - floor(x)` with 0.5; a tie goes to the even neighbour |
| `round(x, digits)` | with `round` | `round(x * 10 ^ digits) / 10 ^ digits`, tested. The reference evaluator computes this already |
| `pmin(a, b)` | Blocked, tested on columns | `if (a <= b) a else b`. Refused for a vector beside a single value |
| `pmax(a, b)` | Blocked, tested on columns | `if (a >= b) a else b`, likewise |
| `sqrt(x)` | Primitive | Accuracy. `x ^ 0.5` differs from the correctly rounded root in the last digit for 89 of 200,000 random values |
| `exp(x)` | Primitive | Accuracy. `2.718281828459045 ^ x` is off by up to `4e-14`, against `2e-16`, because the base is rounded |
| `log(x)`, `log2(x)`, `log10(x)` | Primitive | Accuracy. Halving `x` and summing a series is off by `3e-16` to `4e-16`, against `1e-16` |
| `some(x)` | Now, tested | `match x { None => FALSE, _ => TRUE }`. The checker still learns that `x` is present |
| `none(x)` | Now, tested | `match x { None => TRUE, _ => FALSE }` |
| `coalesce(x, y)` | Blocked, tested | `match x { None => y, v => v }`. The built-in evaluates `y` only where `x` is missing; a definition evaluates it always, so a fallback that fails stops the run |
| `length(x)` | Now, tested | `reduce(x, 0, fn(n, v) n + 1)` |
| `rev(x)` | Now, tested | `1..length(x) \|> map(fn(k) x[length(x) + 1 - k])` |
| `unique(x)` | Now, tested | keep each position whose value is not among those before it, where `None` equals `None` |
| `sort(x)` | Blocked, tested | for each `k`, the greatest value whose rank is at most `k`. Gives `Float?` where the built-in gives `Float` |
| `seq(from, to, by)` | Now, tested | `map(0..Int(floor((to - from) / by)), fn(k) from + k * by)` |
| `map(x, f)` | Blocked | `reduce`, adding `f(v)` each time |
| `keep(x, f)` | Blocked | `reduce`, adding `v` where `f(v)` |
| `reduce(x, init, f)` | Primitive | The one way to repeat a step; the language has no recursion |
| `str_length(s)` | Blocked | `length` of the characters |
| `str_trim(s)` | Blocked | drop white space from both ends of the characters |
| `str_starts(s, p)`, `str_ends(s, p)` | Blocked | compare the first or last characters with those of `p` |
| `str_to_lower(s)`, `str_to_upper(s)` | Primitive | They need Unicode's tables of case |
| `str_detect(s, p)` | Primitive | A `Regex` cannot be taken apart. A plain-text pattern would be definable from characters |
| `parse_int(s)` | Blocked | `reduce` over the digits; bad text must fail |
| `parse_float(s)` | Primitive | The nearest Float to a decimal text needs exact decimal arithmetic |
| `parse_bool(s)` | Blocked | `match s { "TRUE" => TRUE, "FALSE" => FALSE, _ => None }`, tested for `parse_bool_or_none`. The usual form must fail |
| `parse_date(s, format)` | Blocked | read the fields, then count days from `d"0001-01-01"`; bad text must fail |
| `absolute(p)` | Primitive | It reads where the project is, which is outside the language |
| `year(d)`, `month(d)`, `day(d)` | Now, tested | Seven lines of arithmetic on the day count. The same arithmetic in Python was right for every date from 0001 to 9999 |
| `wday(d)` | Now, tested | `(d - d"2001-01-01") % 7 + 1` |
| `yday(d)` | Now, tested | `d - floor_date(d, "year") + 1` |
| `floor_date(d, unit)` | Now, tested | `d - days(day(d) - 1)` for a month, less `months(month(d) - 1)` for a year, and `d - days(wday(d) - 1)` for a week |
| `hour(t)`, `minute(t)`, `second(t)` | Blocked | division of the seconds since midnight |
| `days(n)`, `months(n)` | Primitive | The only way to make a Duration and a Period |
| `years(n)` | Now, in the library | `months(n * 12)` |
| `positive`, `nonnegative`, `nonzero`, `ratio` | Now, in the library | `if` with a comparison |

### Reductions

| Function | Class | Definition or reason |
|---|---|---|
| `sum`, `prod`, `min`, `max` | Primitive | One form, the fold. Nothing else reads a whole column |
| `any(x)` | Blocked, tested | `coalesce(max(x), FALSE)`. Wrong under `keep`, where `TRUE` beside a missing value is `TRUE` |
| `all(x)` | Blocked | `coalesce(min(x), TRUE)`, likewise |
| `n()` | Blocked, tested | `sum` of a column of ones |
| `first(x)`, `last(x)` | Blocked, `first` tested | `max(if (row_number() == 1) x else None, missing = skip)`. `max` needs an order, which an enum will not have by default |
| `mean(x)`, `sd(x)`, `mad(x)` | Now, in the library | |
| `var(x)` | Now, plain form tested | The sum of squares of `d - mean(d)`, where `d` is `x - mean(x)`, over `nonzero(sum(some(x)) - 1)`. Without the second mean it is off by `5e-4` for values near `1e15`; with it, by `2e-16` |
| `median(x)` | Now, tested | the middle of two values found with `rank`, `max` and `if`. It needs a type annotation today |
| `n_distinct(x)` | Blocked, tested | `max(rank(x, ties = dense))`. Under `keep` the built-in also counts missing as a value |

### Windows

| Function | Class | Definition or reason |
|---|---|---|
| `lag(x, n)` | Primitive | Nothing else reads another row |
| `lead(x, n)` | Blocked, tested | `lag(x, -n)`. Tested as `lag` with the order reversed |
| `row_number()` | Blocked, tested | `cumsum` of a column of ones |
| `rank(x, ties)` | Primitive | Nothing else compares a row with every other row of a column. `average` is half the sum of `min` and `max`, and `max` is `n() + 1 - rank(-x, ties = min)` for numbers, both tested |
| `cumsum(x)` | Primitive | A total that grows by row; `lag` cannot refer to its own result |
| `cummean(x)` | Now, tested | `low + cumsum(Float(x) - low) / cumsum(if (some(x)) 1 else 0)`, where `low` is `min(x)` |
| `percent_rank`, `center`, `scale`, `standardize`, `rescale` | Now, in the library | |

### Verbs

| Verb | Class | Definition or reason |
|---|---|---|
| `filter`, `mutate`, `select`, `arrange`, `summarize` | Primitive | Nothing else removes rows, adds columns, chooses columns, sets an order or makes groups |
| `rename(new := old)` | Blocked | `select` with every other column in its place |
| `count(a, b)` | Blocked, tested | `summarize(n := n(), by = keys)` |
| `distinct(a, b)` | Blocked, tested | `summarize(by = keys)` |
| `slice_head(n)` | Blocked, tested | `filter(row_number() <= n)` |
| `slice_min(x, n)`, `slice_max(x, n)` | Blocked, tested | `filter` on `rank(x, ties = min)`, or on `rank(-x, ties = min)` for a number |
| `slice_sample(n, seed)` | Primitive | Nothing else draws at random from a seed |
| `left_join` | Primitive | Nothing else reads two tables side by side |
| `inner_join` | Blocked, tested | `left_join` with a marker column on the right, then `filter` |
| `right_join` | Blocked, tested | `left_join` with the tables exchanged, then `select` |
| `full_join` | Blocked, tested | `left_join`, then `bind_rows` of the right rows that `anti_join` finds |
| `semi_join`, `anti_join` | Blocked, tested | `left_join` with the distinct keys of the right table, then `filter` |
| `expand(a, b)` | Blocked, tested | `distinct` on each column, joined on a constant |
| `complete(a, b)` | Blocked, tested | `bind_rows` of the combinations from `expand` that `anti_join` finds |
| `bind_rows` | Primitive | Nothing else puts rows of two tables in one |
| `pivot_longer` | Blocked | `bind_rows` of one `select` for each column |
| `pivot_wider` | Blocked, tested | `summarize` with `max(if (name == level) value else None, missing = skip)` for each level |
| `assert_key` | Primitive | It gives the checker evidence that a key is unique |
| `validate` | Blocked | the share of rows that fail each check, against its limits |
| `pull(t, column)`, `lookup(t, k = v)` | Primitive | The only ways from a table to a vector and to a row |

## Plan

[The complete list](#the-complete-list) replaces the classification settled on
2026-12-25. The stages below come first. The work then goes on until only the primitives of
the list are left, and each stage updates its counts.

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

1. **The primitive set** was a table that [the complete list](#the-complete-list) replaces.
   `cumsum` stays a primitive for now.
2. **An external is declared as typed OCaml data**, as `Definition.t` is.
3. **Verbs as definitions** wait for the last stage. They need keys of any number
   and a policy that passes through the call.
4. **The divisor of `mean`.** The definition divides by a count that cannot be
   zero where the result is present. The checker knows that fact
   (`countPresent_pos`), so a user's own copy of `mean` needs no check that `mean`
   does not.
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
