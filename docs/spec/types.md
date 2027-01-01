# Types

## Inference

Types are inferred by Hindley–Milner inference extended with row
polymorphism, built-in constraints, shapes, optional values, row-domain and
order properties, and refinements. Bindings generalise over unsolved type and
shape variables and their constraints; each use instantiates them independently:

```text
station(note) := note.station      # ({station: a, ...r}) -> a
```

## Inference core

The implementation must define and test a small inference calculus before
extending the standard library. The internal judgment for an expression
records its value type, optionality, shape, row domain, order, refinements,
evaluation scope and outstanding constraints. Function schemes quantify only
variables and constraints not free in the lexical environment. Snapshot
proofs remain tied to their concrete instantiation, not quantified facts.

A parameter is an expression, a key name or a selector. Every expression
type carries a shape index (scalar, vector or column) and a presence index
(required or optional), each possibly a variable, and consumption sites
constrain them. A reduction requires a collection, an index or range bound
requires a single value and `x[i]` requires a vector. These constraints
propagate through calls and higher-order arguments like any other part of a
scheme. A column-shaped argument is a deferred expression: it carries a
resolved lexical environment, column dependencies and a schema requirement
for each consuming stage, and is not a materialised vector. Key names
require a single column reference; selectors require a statically resolvable
selection. A name used both as a key and an expression denotes that column
at each expression use. When a parameter's shape constraints have no
solution, for example a range bound and a reduction of the same parameter,
checking fails with `shape-conflict`, naming both uses. Split the parameter
into two, or annotate it with a shape every use accepts.
`first_share(x) := x[1] / sum(x)` needs neither: both uses hold for a
vector, so it is `([Number]) -> Float?`.
A scalar operand broadcasts in pointwise operations inside a verb, but a
single value is never reinterpreted as a column: a reduction of an
expression that depends on no column or vector is rejected, written inline
or reached through a helper.

The following rules constrain elaboration:

1. Resolve lexical references to binding identities and column references to
   stage-relative names. Retain ambiguity errors at the original resolution
   site; substitution never resolves an already-bound lexical reference again.
2. Instantiate function schemes at calls; collect row-field requirements,
   numeric constraints, shape and presence constraints and scope requirements
   from all uses.
   Solve record rows by field name, with open row variables for unused fields.
3. For a common-type site, unify identical nominal/structural types, lift
   optionality if either operand is optional, and choose Float for mixed
   primitive numbers. Apply recursively to compatible fields. Record promotion
   obligations separately from unification. Unconstrained literals default only
   after contextual constraints are solved; generalise numeric literal constraints
   in reusable functions.
4. Scalar operands broadcast; aligned columns combine only within a common
   domain, vectors require equal length. Reduction signatures consume a
   collection in its enclosing scope and return one value per group; transforms
   return aligned values. Propagate these constraints through function schemes.
   Do not infer a reduction merely because a result is scalar.
5. Elaborate verbs in stage order, applying their schema, key and order rules.
   Resolve selectors and check substituted expressions at every consuming stage.
   Refine facts along guards and filters; conservatively discard invalidated facts.
   Solve lexical policy defaults and then outstanding contextual policy constraints.
6. Reject contradictory constraints. For underdetermined key or selector
   parameters or result schemas, report the relevant uses and request an
   annotation or explicit schema. Do not choose a meaning based on host evaluation.

Optional parameter annotations `Value<T>`, `Column<T>`, `Key<T>` and
`Selector` constrain parameters only; they are not runtime containers.
`Value<T>` fixes the parameter's type, including its shape, to `T`.
`Column<T>` requires a collection with element type T: a deferred column
expression at its consuming stages, or a whole vector outside a table.
`Key<T>` requires a column name with compatible element type.
For a key used as an expression, retain the name and resolve its value
at the consuming stage. These annotations may appear only on parameters.
The existing type-argument grammar covers their spelling. Ordinary annotations
constrain value types and presence without fixing the shape, so
`f(x: Float) := x * 2.0` still lifts over vectors and columns. At a higher-order call, instantiate the function argument's scheme as for an
ordinary HM use, preserving its contextual constraints in the instantiated
type. The receiving function must supply those requirements. This does not
introduce first-class polymorphism or require rank-N types.

### Contextual requirements

A function type carries the contextual requirements of its body as a
coeffect: evaluation scope (whole vector, group, row), unresolved missing
policies, row-domain alignment and order requirements. These are inferred,
never written. Syntax-directed rules:

1. **Variable.** Instantiating a scheme copies its requirements with fresh
   scope, domain and policy variables.
2. **Abstraction.** Requirements that arise in a function body from its
   parameters become the function's latent requirements. They are not
   requirements of the defining context.
3. **Application.** Applying a function adds its latent requirements to the
   application. A parameter of function type contributes the requirements of
   whatever function is passed for it, so a higher-order function's scheme is
   generic in them, as with effect polymorphism.
4. **Discharge.** A verb discharges requirements against its context: `by =`
   supplies the group scope, `missing =` and lexical defaults supply
   policies, and the stage supplies the row domain and order. A requirement
   still unresolved at a top-level binding or verb stage is a type error at
   that site.

```text
center(x) := x - mean(x)        # requires: group scope over x's domain
apply(f, x) := f(x)             # requires: whatever f requires
data |> mutate(z := apply(center, value), by = group)
```

Here `apply(center, value)` inherits `center`'s group-scope requirement,
which `mutate(..., by = group)` discharges, so `mean` runs per group exactly
as in `mutate(z := value - mean(value), by = group)`.

Displayed signatures must show these requirements. A function whose body
reduces a parameter needs a column, so `center` shows as
`center : (Column<Number>) -> Column<Float>`, not `(Number) -> Float`, and
`center(2.5)` is rejected with a message that refers to that signature. Its
result has no `?` because `mean` over a column with no missing values is
missing only when there are no rows, and then `x - mean(x)` has no entries
([Missing values](missing.md#results)); a result that can still be missing,
such as `total : (Column<Float>) -> Float?`, shows it.
`Column<T>` in a result is display notation for a column-shaped result, not
annotation syntax; on a parameter it is also the annotation above.
Signatures are simplified before display: shape and presence variables that
leave the choice to the caller are not shown, so `square` is
`(Number) -> Number`. A parameter that must be a collection shows as
`Column<T>`, the same as its annotation: `total(x) := sum(x)` is
`total : (Column<Float>) -> Float?` and accepts a column, or a whole vector
outside a table.

The requirements follow the type, separated by `;`, in a fixed order: the
parameters reduced in the caller's group scope, whether a row order is
needed, and the missing policies still open. Each names the reductions
responsible; a missing-policy clause omits them when they are the ones
already listed for the same parameters:

```text
center : (Column<Number>) -> Column<Float>; reduces x per group (mean); needs missing = when x can be missing
opening : (Column<a>) -> a?; reduces v per group (first); needs row order (first)
gap : (Column<Number>, Column<Number>) -> Float?; reduces x and y per group (mean); needs missing = when x or y can be missing
shift : (Column<Number>) -> Float?; reduces x per group (mean, sum); needs missing = when x can be missing (sum)
```

Each `Number` in a signature is its own number type, so the parameters of one
call can mix `Int` and `Float`. A `Number` result is `Float` when any number it
is computed from is `Float`, and `Int` otherwise.

A parameter that only takes a vector has no group scope, so
`first_share : ([Number]) -> Float?; needs missing = when x can be missing (sum)`
lists only its missing policy. A verb that calls `opening` on a table without
a row order is rejected with `unordered-slice`, as `first` written inline
would be.

A pooled `summarize` may see no rows, so a reduction there has no value
even over a column with no missing values
([Missing values](missing.md#results)). Using it where a present value is
needed, such as an `if` condition, is `empty-rows`, written inline or
reached through a helper, with the reduction as a related location.

A missing-policy requirement that reaches a verb or top-level binding
unresolved is reported at the outermost helper call, with the reduction in
the helper's body as a related location.

Missing policies are implicit parameters. A reduction with no explicit
policy requires one exactly when the presence index of its input is
optional. `missing =` on a call or verb supplies it, and a lexical
`set missing` supplies it at the definition, which is why such a policy
stays fixed. A requirement still open in a helper's body becomes part of the
helper's scheme and is instantiated at each use, in the caller's context.

Schemes are principal for this core: types, shape and presence indices,
`Number` constraints and missing-policy implicits. Inference is
Hindley–Milner over a constraint domain with principal solutions (HM(X)):
shapes and presences form finite lattices, elementwise operations take the
join of their operands' indices, and a scheme quantifies over the variables
and residual constraints not free in its environment. The result of checking
never depends on the order in which subexpressions are visited, and
extracting an expression into a helper or inlining a call never changes
whether a program checks or what it computes. The rules and a proof sketch
are in [Inference](../theory/inference.md). Refinements, row domains, order
and staged row operations are outside this claim; for them, inference aims
for a most general supported scheme. The implementation must publish
syntax-directed rules for these extensions, specify deterministic
ambiguity and defaulting rules, and test extraction/inlining equivalence for
hygienic, well-typed helpers.
Adding columns at a later stage must not capture a lexical reference fixed
at the original resolution site. New ambiguities at a genuinely new resolution
site are errors. The compiler must not depend on backend-specific inference.

## Value types

| Type | Values |
| --- | --- |
| `Bool` | `TRUE`, `FALSE` |
| `Int` | integers from `-9_007_199_254_740_991` through `9_007_199_254_740_991`, that is ±(2^53 − 1) |
| `Float` | finite 64-bit floating-point numbers |
| `String` | UTF-8 text |
| `Path` | a file location relative to the project root ([Reading and writing](tables.md#reading-and-writing)) |
| `Date`, `Time`, `DateTime<Z>`, `Duration`, `Period` | [Dates and times](#dates-and-times) |
| `Regex` | patterns in the regex dialect ([Standard library](stdlib.md#regex)) |
| `T?` | a `T` or `None` |
| `[T]` | vectors |

| `{a: A, b: B}` | records |
| `A -> B` | functions |
| `Table<{...}>` | [tables](tables.md) |

There is no null, NA, NaN or infinity.

## Constraints

| Constraint | Types |
| --- | --- |
| `Number` | `Int`, `Float` |
| `Comparable` | numbers, `String`, `Bool`, dates and times of compatible types, enums deriving `comparable` (listed order), vectors of comparables (lexicographic), newtypes deriving `comparable` |
| `Sortable` | every `Comparable` type, and unordered enums (listed order); only `sort` asks for it |
| `equatable` | `Int`, `Float`, `Bool`, `String`, dates and times, enums, and vectors, records and variants with equatable components; eligible newtypes |
| `showable` | primitive values, tables and composites of showable values; not functions |

There are no user-defined type classes.

## Shapes and lifting

Every expression has a shape: a scalar, vector, row-aligned column expression,
or table. A column also carries its row-domain identity and inherited row
order (see [Tables](tables.md#order)); an unordered column is a bag of
observations, not a set of distinct values. Element comparability is separate
from observation order. Vectors have an intrinsic position order.

- A function whose body uses only scalar operations lifts element-wise over
  columns and vectors, as do operators and scalar builtins:
  `square([1, 2, 3])` is `[1, 4, 9]` and `[1, 2] + [3, 4]` is `[4, 6]`.
  Lifting is shape and presence polymorphism, not a rule at the call:
  `square : Number@s -> Number@s` for every shape `s`, and an operator's
  result has the join of its operands' shapes. A function whose parameter
  must be a vector receives one whole, because its most general instance
  already matches.
  `==` and `!=` lift when one side is known to be a single number, string,
  Bool, date or time: `[1, 2] == 2` is `[FALSE, TRUE]`. Between two vectors
  they compare the whole vectors and return one `Bool`. `<`, `<=`, `>`, `>=` and
  `~=` take at most one vector: between two they are a type error. In a function
  whose parameters can be single values or vectors, each call decides, as if the
  comparison were written there: with `same(x, y) := x == y`, `same([1, 2], 2)`
  is `[FALSE, TRUE]` and `same([1], [2])` is `FALSE`. The function's type keeps
  the choice open when it is passed as a value or called from another function. `if` with a vector
  condition chooses at each element; `if` with a scalar condition returns
  either branch whole. `match` and `match?` choose at each element of a vector
  or column subject, and once per group for a group's value such as `sum(x)`.
  Several subjects lift together. A name bound to the
  subject stands for all of it, so a reduction in an arm reads every element.
  Lifted vectors must have equal lengths: a mismatch is a type error when
  both lengths are known statically and a dynamic `length-mismatch` error
  otherwise. A length is known statically when it follows from the program: from
  a list, a range, a slice or `map`, through names, functions, `if` and `match`.
  It may also be known only as the length of another vector: `rev(v) + v` needs
  no check, whatever `v` holds. Checked execution compares the lengths of the
  other vectors, such as two columns pulled from tables.
- Reduction and transform constraints propagate through calls and higher-order
  functions, separately for each parameter. A consumed collection is the
  entire vector or current group; a scalar reduction broadcasts to that group
  when combined with a column. Nested reductions evaluate inner results first;
  they do not introduce another grouping level. Reducing a scalar is an error
  unless it is a one-value-per-row broadcast expression in a table context.
- Single values broadcast. Vectors of different lengths do not combine; no
  recycling. A vector of one item is still a vector, so it does not broadcast. A materialised vector is not implicitly aligned with table rows.
- Columns from different table stages cannot be combined as materialised
  values. A name bound to a column, or to a reduction over one, keeps the rows
  of the stage that bound it, so a stage of another table cannot read it
  (`row-domain-mismatch`). A single value has no rows and can be read anywhere.
  Table-expression parameters instead use the substitution semantics in
  [Tables](tables.md#column-names).
- The TransformIR records evaluation scope, shape, domain, order, required
  constraints and unresolved missing policies. Function generalisation and
  instantiation preserve these properties; no user-visible lifting annotations
  are required. Hover shows the chosen lifting.
- Every conditional construct elaborates to one guarded choice in the typed
  core: `if`, `match`, `:= ... else`, `coalesce`, `and` and `or`. A guarded
  choice selects an operand per element for lifted expressions, and once per
  group for scalar conditions. The rules below apply to all of them alike.
  - Only selected element-wise computations run, and only they may fail.
    Inactive operands cannot fail. All operands must type-check under their
    guards, including inactive ones.
  - A reduction inside an operand keeps its full enclosing group scope. It
    reads the whole group's input. It is demanded if any row of that group
    selects the operand, and only a demanded reduction may fail. A target
    program may compute one that is not demanded, because nothing reads it.
  - A running total inside an operand, `cumsum` or `cummean`, also reads its
    whole group's input, including rows that select another operand. Each row
    demands only its own prefix, so it fails only where a row that selects the
    operand has a prefix that leaves the range. In
    `if (used) cumsum(x) else 0`, an overflow at a row where `used` is false
    is not an error.
  - A guard refines the values it tests at the selected rows. It never refines
    the input of a reduction, which spans rows the guard did not select.
  - Nested guarded choices compose.

  For `mutate(result := coalesce(x, mean(y)), by = g)`: in a group where every
  `x` is present, `mean(y)` is not demanded; in a group with a missing `x`, it
  reads all of that group's `y`.

## Optional values

- `T?` is a `T` or `None`; `Some(v)` matches a present value. Nested options
  are flattened. A `T` lifts to `T?` without an explicit constructor.
- `[T]?` is a whole vector or `None`; `[T?]` is a vector whose items may be
  `None`. A column's missingness is per row: `Column<T?>`.
- A `T?` is accepted as `T` only when presence has been established.
- Arithmetic and ordinary comparisons propagate `None`. Comparing directly
  against literal `None` using `==` or `!=` is a type error: use `none(x)` or
  `some(x)`. These predicates return present `Bool` and refine their operands.
- Boolean operators use three-valued logic: `FALSE and None` is `FALSE`,
  `TRUE or None` is `TRUE`, `TRUE and None` and `FALSE or None` are `None`,
  and `not None` is `None`. `and` and `or` skip an unnecessary right operand
  where the left operand determines the result.
- `a ?? b` and `coalesce(a, b, ...)` are one operation: operands evaluate left
  to right, once, only where every preceding operand is absent; for columns,
  under the unresolved-row mask with group-scoped reductions intact. The
  result has the common payload type and is required when any operand is
  required, so `income ?? 0` is `Int`. All operands are checked statically.
- `match?`, `Some`/`None` patterns and the missing policies also handle absence.
  `if` and match guards require `Bool`; `filter` also accepts `Bool?` with a
  policy. The two branches of a conditional and all match arms infer a common
  type and compatible shape.
- Presence and sign refinements follow successful tests, including conjunctions
  and negated presence tests, in branches and filters. After `filter(some(x))`,
  `x` is present; after `filter(x > 0, missing = skip)` it is present and
  positive. With `keep`, a retained unknown predicate proves neither
  presence nor unconditional sign unless the predicate implies it for every
  retained present value. Replacing a column invalidates its old refinements.

## Numbers

- `Int` is the exact integers of the range in the value type table, every one
  of which binary64 represents exactly. `Int` and `Float` stay distinct types
  whatever a host stores them as. `Int` arithmetic is exact; a result outside
  the range fails with `arithmetic-overflow` and never rounds, wraps or
  becomes `None`. An integer literal outside the range is an `int-range` error.
- `Float` uses IEEE 754 binary64, round-to-nearest ties-to-even. Nonfinite
  arithmetic results fail; subnormal results and underflow to signed zero are
  valid. The checker never infers a nonzero result when rounding may erase it.
- Numeric common types follow Julia-style promotion: `Int` with `Int`
  remains `Int`; a mix with `Float` promotes to `Float`. Promotion is
  implicit in arithmetic, numeric comparisons, numeric function arguments,
  compatible record/vector fields and common-type contexts (branches,
  reshaping, row binding). Every `Int` converts to `Float` exactly. No
  implicit conversion from floats to integers (except exactly adaptable
  literals), booleans to numbers,
  or between nominal types. Join keys
  do not promote. Inference chooses the result type independently of values.
- Numeric literals adapt exactly to their inferred context and default to
  their lexical type only when unconstrained. `inc(x) := x + 1` remains
  polymorphic over numeric inputs. A captured binding promotes like a
  literal: with `m := 3`, `f(x) := x * m` is `(Number) -> Number`, so
  `f(2.5)` is `7.5`, as `2.5 * m` is. Arithmetic never forces a parameter to
  the type of a captured value or of another parameter. Each operation in a
  helper takes its type from the arguments of the call, exactly as it does
  written inline: with `f(a, b, c) := a * b * c`, `f(i, j, x)` multiplies the
  `Int`s `i` and `j` exactly, reports `arithmetic-overflow` if that product
  leaves the range, and only then promotes it to multiply by the `Float` `x`.
  The same holds when a helper is passed as a value.
- `Number` may annotate a parameter or result: `f(x: Number) := x * 3`
  accepts `Int` and `Float` and returns the promoted type. It names the
  constraint in the table above, not a runtime type; values are always `Int`
  or `Float`. A decimal literal may round to its nearest
  finite binary64 value; adaptation of an integer literal to Float is exact.
- A helper parameter added to or subtracted from a `Duration` (`days(n)`) is
  `DateOrDuration`, and one added to or subtracted from a `Period`
  (`months(n)`, `years(n)`) is `DateOrPeriod`; the result has the
  parameter's type. Each call settles it: `shift(d) := d + days(1)` gives a
  `Date` for a `Date` and a `Duration` for a `Duration`, as the inlined
  expression does. A parameter from which a `Date` is subtracted is a `Date`.
- `/` returns `Float`; `div(a, b)` takes integers and truncates toward zero.
  `%` is modulo with the sign of the divisor. Both operands of integer-to-float
  arithmetic use checked promotion. `div` and `%` require nonzero divisors.
- `x ^ y` returns `Float` for all numeric operands. Positive bases admit any
  finite exponent. A zero base admits nonnegative exponents (`0 ^ 0 = 1.0`);
  a negative base requires a whole exponent, including a whole Float.
  Negative integer powers are fractional. Domain requirements must be
  established as below; overflow is an arithmetic error.
- `==` and `!=` always use exact value equality and its negation, including
  Float and named constants. Vectors and tuples compare by position, records
  by field name and variants by constructor and fields, giving one Bool. For scientific comparisons with rounding
  tolerance, use `a ~= b` (also `a ≈ b`), which uses
  `abs(a-b) <= max(atol, rtol * max(abs(a), abs(b)))`, with `atol = 0.0` and
  `rtol = sqrt(eps(Float))` (about `1.49e-8`). This is Julia's symmetric
  `isapprox` convention, based on IEEE binary64 machine epsilon `2^-52`, not
  an IEEE-prescribed equality tolerance. `is_approx(a, b, atol = ..., rtol = ...)`
  accepts finite nonnegative tolerances. Zero compares equal to signed zero.
  Relational key equivalence is exact, including for floats (see Tables),
  never approximate. Implement comparisons without overflowing intermediates.
- `round(x, digits = 0, ties = even)` rounds half to even; `ties = away`
  rounds half away from zero. `digits` is Int; negative digits round to
  powers of ten. A nonfinite result fails; signed zero is retained. `prod`
  returns `Float` when defined, otherwise `None`.

### Refinement-aware exhaustiveness

A `match` or `match?` is exhaustive when its arms cover the subject's
established domain, not necessarily its primitive type. Domain facts come from
inferred interval refinements, validated contract bounds, flow refinements of
preceding transformations and admissible snapshot evidence. A function whose
arms do not cover its parameter's type carries the uncovered domain as a
latent requirement in its scheme; each application discharges it from the
argument's facts or is rejected with `nonexhaustive-match` naming the
uncovered interval. There is no new syntax.

```rupam
elevation(x) := match? x {
  1..<1000 => "Low",
  1000..<1500 => "Medium",
  1500..<2000 => "High",
  2000..3000 => "Very high",
}
```

`elevation` requires every present argument to lie in `[1, 3000]`.

### Sign, interval and presence refinements

A numeric type may carry a comparison with a numeric literal after the type,
or an interval written in range notation after `in`:

```rupam
type Positive = Float > 0
type Negative = Float < 0
type SmallCount = Int <= 100
type Adult = Int >= 18
type NonZero = Float != 0
```

`Float? > 0` means every present value is positive. `T > n` is `T in n<..`,
`T >= n` is `T in n..`, `T < n` is `T in ..<n` and `T <= n` is `T in ..n`;
`!= 0` excludes zero and takes no other literal. `rupam fmt` keeps the form
written.

| Interval | Rupam |
| --- | --- |
| [0, 1] | `Float in 0..1` |
| [0, 1) | `Float in 0..<1` |
| (0, 1] | `Float in 0<..1` |
| (0, 1) | `Float in 0<..<1` |
| [0, ∞) | `Int in 0..` |
| (−∞, 1] | `Float in ..1` |

Bounds use the symmetric interval notation of [Syntax](syntax.md#ranges-and-indexing)
and are numeric literals. Common domains:

```rupam
type Probability = Float in 0..1
type Correlation = Float in -1..1
type Percentage = Float in 0..100
type Latitude = Float in -90..90
type Longitude = Float in -180..180
type Count = Int in 0..
```

A refined
annotation on a helper parameter is a latent requirement recorded with the
helper's propositions: each call checks the argument's known interval against
it, and the body may assume it. A refined annotation on a binding is checked
where it is written. A type alias carries its interval, so
`type Probability = Float in 0..1` refines every use.

An interval is a refinement like the sign forms (`Float > 0` is
`Float in 0<..`): it has no runtime representation, flows through inference,
discharges obligations, establishes match exhaustiveness and is established
from the same sources below, including validated contract bounds.
Applying a refined parameter to a value whose interval is
not entailed is a `refinement-required` diagnostic naming the uncovered part.
Integral-valuedness and presence are also inferred. These properties have no
runtime representation. Exact constant and interval facts may be retained
internally to discharge obligations, without adding user-defined refinements.

| Operation | Requires on present operands |
| --- | --- |
| `a / b`, `div(a, b)`, `a % b` | `b != 0` |
| `sqrt(x)` | `x >= 0` |
| `log(x)`, `log2(x)`, `log10(x)` | `x > 0` |
| `x ^ y` | `x > 0`, or `x >= 0` and `y >= 0`, or whole `y` and (`x != 0` or `y >= 0`) |

Sources:

- literals, by value, and constant evaluation;
- sound arithmetic on refined operands: nonnegative sums and products remain
  nonnegative; positive integer products remain positive on successful
  execution; Float products and divisions can underflow. `abs`, even
  powers, `sqrt` and `exp` are nonnegative; `abs` of a nonzero value is
  positive. `sqrt` of a positive finite value is positive. Infer stronger facts
  only when valid for the actual representation;
- a count of present values beside a reduction of them. In
  `sum(x) / sum(some(x))` the count is zero only when no value is present, and
  then the sum is `None` and nothing is divided;
- interval arithmetic on a table's columns: a column carries an interval and
  a nonzero fact, `filter` adds them, and `mutate` computes them for the new
  column from `+`, `-`, `*`, negation, `abs`, rounding, and conversion between
  `Int` and `Float`.
  After `filter(age >= 18 and age <= 65)`, `mutate(remaining := 100 - age)`
  gives `remaining` the interval `35..82`. `Int` intervals have closed
  integer bounds; `Float` bounds are closed unless an exact zero bound
  survives addition, so a sum of positive `Float` values is positive and a
  product may underflow to zero. `Int` intervals lie within the Int range: an
  unbounded side ends at the range limit, a bound past a limit is that limit,
  and an interval wholly outside the range is empty. `select` and
  `rename` carry intervals, `summarize` and the pivots keep those of the
  columns they keep unchanged, and joins keep none;
- relations between columns, kept as octagon bounds: `x - y` or `x + y` lies
  in an interval, learned from comparisons whose sides are sums and
  differences of at most two columns and constants (`a < b`, `a + 5 < b`,
  `a + b <= 100`, `a >= -b`), and closed under combination: two bounds sharing
  a column yield the bound on the other two, and `x - y` with `x + y` bounds
  `x` itself. Relations and column intervals tighten each other, so after
  `filter(age < income and income < 1000)` `age` is `<= 998`, and after
  `filter(age + income <= 100 and income >= 30)` it is `<= 70`. After
  `filter(a < b)`, `b - a` is `>= 1` for `Int` and `> 0` for `Float`. `Float`
  relations carry only exact zero bounds, because offsets would not survive
  rounding. A relation ends when either column is replaced or dropped;
  `select` and `rename` carry it, joins keep none;
- residue classes of `Int` values: `x % m == r` holds for every value, learned
  from filters such as `x % 2 == 1` (and `x % 2 != 0`) and from constants, and
  carried through `+`, `-`, `*`, negation, `abs` and disjunction. A class with a
  nonzero residue makes the value nonzero, so after `filter(x % 2 == 1)`,
  `10 / x` needs no further proof. Interval bounds round to the class, and
  `x % m` is the constant residue when the class determines it, otherwise
  `0..<m` for positive `m` and `m<..0` for negative `m`;
- `n()` is `> 0` within a nonempty group and `>= 0` over an arbitrary table;
- comparisons and presence tests in filters, `if` branches and match guards;
- match patterns: a range or numeric literal arm knows its bounds, an arm
  after an unguarded half-line arm (`..<18`, `65..`) knows the complement, an
  arm after an unguarded `0` arm knows the subject is not zero, as the `else`
  of `if (x == 0)` does, and a variable bound to the whole subject carries the
  subject's facts and requirements. An arm after a pattern with alternatives
  (`0 | ..<0`) knows this for each of them. None of these say that the subject
  is present. Known bounds count toward exhaustiveness, so after
  `filter(age >= 0)` the arms `0..<18` and `18..` cover `age`;
- calls of helpers that return a Boolean. A helper's scheme records two
  propositions about its parameters: what holds when it returns `TRUE` and what
  holds when it returns `FALSE`, each a conjunction of presence, interval and
  nonzero facts, inferred from the body and instantiated at the arguments.
  `adult(age) := age >= 18` used in `filter(adult(age))` refines `age`
  exactly as `filter(age >= 18)` does. `and`, `or` and `not` combine
  propositions: a disjunction keeps only what both alternatives establish. An
  `if` proves present only what both of its branches need:
  `filter(if (y > 0) x > 1 else x < 9, missing = skip)` proves `x` present.
  A branch that known facts rule out adds nothing to the range of an `if`.
  Facts about non-column arguments are not retained;
- validated contract assertions that entail the property;
- `positive(x)`, `nonnegative(x)` and `nonzero(x)` return the refined value
  or `None`; `ratio(a, b)` returns `None` for missing operands or zero divisor,
  otherwise `a / b`. They have no domain requirement themselves, and their
  results carry the refinement for their present values, as any
  `if c then x else None` carries what `c` establishes about `x`.

A missing domain proof is a pending obligation if it concerns a concrete,
pure computation over a fully known snapshot; otherwise it is a type error.
An operand whose known interval and residue class exclude every valid value
is a `refinement-required` error where it is written. Inside a
helper, an unproven requirement on an operand that mentions the helper's
parameters becomes a latent requirement of the helper: each call substitutes
its arguments and checks it again, so it becomes an error at a call that
passes an invalid value, passes on to the calling helper, or becomes a pending
obligation over the caller's data. An unproven operand that depends on a
foreign call is a `refinement-required` error, since no snapshot can establish
it. During exploration, inspect all relevant present operands at the
operation's actual evaluation scope, respecting guards. Explicit locking accepts
successful snapshot-specific proofs; failed obligations identify the invalid
domain and suggest a filter or safe helper. Checked execution reports a failed
obligation as `refinement-required`, the code of the static error, before it
reports any overflow of the same operation. This includes `%` by zero, whose result
would otherwise be missing or NaN. A known-invalid constant is rejected
immediately. Unknown generic inputs retain domain constraints until instantiated.
Snapshot evidence cannot generalise into a function promise or establish a
refinement on unrelated rows, stages or inputs. The schema and diagnostics
identify static, contractual and snapshot-specific evidence separately.
Overflow obligations follow the same proof lifecycle (see
[Dialects](dialects.md)); safe helpers do not turn overflow into missing data.

When different rows or groups of one step fail for different reasons, which of
those errors is reported is not specified.

### Conversions

`T(x)` converts, wraps or unwraps explicitly. Conversion preserves value;
where it needs a representability check, failure is an error, not silent
rounding. Optional lifting preserves missing positions.

| From | To | Result |
| --- | --- | --- |
| `Int` | `Float` | exact value |
| `Float` known to be whole | `Int` | same value, checked Int range |
| `Bool` | `Int`, `Float` | `FALSE` is 0, `TRUE` is 1 |
| any `showable` type | `String` | rupam display format |
| enum | the type of its stored values, unless `String` | stored value |
| newtype | its base type | unwrapped value |
| base type | newtype | wrapped value |

`String(x)` and interpolation write an enum as its constructor name and a
newtype as its base value: `Current` and `5`, not `1` and `PatientId(5)`. A
format specification applies to the base value. Printing keeps the wrapper, so
the REPL shows `PatientId(5)`. Table cells show the base value.

The rupam display format writes `Int` in decimal, `Float` as the shortest
decimal that reads back to the same value, with `.0` on whole values and an
exponent from `1e16` up or below `1e-4` (`2.0`, `0.30000000000000004`,
`1e+300`), `Bool` as `TRUE` or `FALSE`, and `String` unchanged. Printing
rounds a `Float` to 4 significant digits first, so the REPL and `show`
print `0.1 + 0.2` as `0.3` and `1.0 / 3.0` as `0.3333`. Printing never
changes a value: interpolation, written files and the agent interface keep
every digit. REPL values
and interpolation use it in every dialect. Where a shown value contains text,
as a REPL value or inside a list, tuple, record or table, the text is written
in double quotes, UTF-8 unchanged, with `\\`, `\"`, `\n`, `\t` and `\r`
escaped and other control characters as `\u{hex}` in lowercase hex. Braces
are shown as they are, so data such as JSON keeps its shape. A `Path` is shown
the same way, as the text it was written with. `Date`, `Time` and `Regex`
values are shown as their literals (`d"2026-07-04"`, `t"09:30:00"`,
`r"^\d+$"`). Unformatted interpolation inserts the ISO date `2026-07-04`,
the time `09:30:00` or the pattern text `^\d+$` without literal delimiters.
`fmt` writes text literals
that read back to the same text: the same escapes, plus `\{` and `\}`.

`floor`, `ceiling`, `round` with nonpositive digits, and `trunc` establish
whole Float results. `Int(round(x))` type-checks; `Int(x)` on an
arbitrary Float is a type error. Being whole is a fact like an interval: it
follows a value through bindings, columns and later stages, and through
`+`, `-`, `*`, `%`, negation and `abs` of whole values. An `Int` converted to
`Float` and a whole constant such as `2.0` are whole.

A whole value outside the Int range is a `conversion-range` error: a static
error when the value is a [constant](#constants) and a dynamic error
otherwise. `Int` does not read text: that is what the
[parsers](stdlib.md#parsing) do. A helper parameter that `Int(x)` converts
needs a type annotation unless its use already makes it a number.

## Records and rows

Records are immutable and structurally typed. A row type
`{revenue: Float, ...r}` contains `revenue` and any other fields. Table rows
are records. Field order is not part of a record or table type.

## Variants and enums

```text
type Quality = | Absent | Invalid | Zero | Valid
type Reading = | Measured(value: Float) | Offline | Fault(reason: String)
```

- A type parameter stands for any element type, optional ones included:
  `type Box<a> = | Boxed(value: a)` makes `Boxed(Some(1.5))` a `Box<Float?>`,
  and `Boxed(Some(v))` and `Boxed(None)` are patterns over it.
- A variant whose constructors have no fields is an enum. Its identity is
  nominal and stored values are distinct values of a single primitive type,
  normally constructor-name strings; explicit stored-value mappings follow
  Syntax.
- An enum is unordered unless it is declared with `deriving (comparable)`, as in
  `type Size = | Low | Mid | High deriving (comparable)`. Unordered means that
  no level is bigger than another, so `<`, `max`, `min`, `rank`, `slice_max` and
  `slice_min` are static errors that say how to declare an order. It does not
  mean that the levels have no sequence: `arrange`, `sort` and `order_by =`
  follow the listed order of the levels for both kinds. `arrange(String(size))`
  sorts by name.
- A constructor that one type declares is written bare. A constructor that
  several types declare is written with its type, `A.Yes`, in expressions and
  patterns; writing it bare is an error that lists the choices. Context never
  chooses between them.
- A column of enums holds constructor names, in the target's categorical type
  with every level in listed order. In R that is a `factor`, with
  `ordered = TRUE` only for an ordered enum. Polars has one kind, `pl.Enum`, for
  both. Files hold stored values, mapped when a file is read or written. An enum
  without a mapping is written to Parquet as a dictionary.
- Every enum is declared with `type`. `as_enum(x, E)` (alias `as_factor`)
  converts stored values to the enum `E`: `as_enum(island, Island)`. The
  declaration must cover every present value, and checked execution reports one
  that it does not. `None` stays `None`, and a level may be absent from the data.
  With `invalid = none`, or as `as_enum_or_none(x, E)`, a value outside the
  declaration becomes `None`.
- Text that is no constructor name is a stored value, as in
  `type City = | NewYork = "new york" | Boston`.
- Renaming or merging levels is an ordinary `match` that returns constructors:
  `match code { "s" | "small" => Small, _ => Large }`.
- Text beside an enum is a static error in a comparison, `in`, a pattern and the
  `levels` of `enum_reorder`. The error names the constructor to write.
- `enum_reorder(x, levels = [High, Low])` lists the levels of an enum in the order
  of `levels` and keeps its type. It is a total `match`: a missing, repeated or
  unknown level is a static error.
- Two listings of one unordered enum mix freely: `==`, `match`, joins and
  `bind_rows` accept them, and a join or `bind_rows` keeps the listing of its
  left or first table.
- Reordering an ordered enum changes what `<` means for that column, so the
  checker tracks the order. Combining two different orders of one ordered enum
  is a static error: in `if`, `??` and `coalesce`, a list, the arms of a
  `match`, `pivot_longer`, `bind_rows`, a fill, `<`, `max` and `min`, and in a
  helper that does any of these. The error shows both orders, where each was
  set, and the `enum_reorder` call that settles them. `==`, `!=`, `in`, the
  subject of a `match` and join keys accept two orders, at any depth in lists and
  records and in helpers, and a join keeps the left table's.
- An order is not written in an annotation: `x: Size` accepts any order. A type
  is displayed with its order, as in `Size(High < Mid < Low)`, only when that
  differs from the declared one.
- Variants with fields are not yet stored in columns, which is an
  `unsupported-column-type` error.
- Exhaustiveness is decided by Maranget's usefulness algorithm. `Bool`,
  `T?`, vectors by length and declared variants have finite heads.
  Numeric patterns are exhaustive when their ranges cover every value. Other
  types require a catch-all. A missing case is reported as a concrete
  pattern.

## Newtypes

```text
type PatientId = new Int
type Usd = new Float deriving (comparable)
```

- A newtype wraps one required `Int`, `Float`, `Bool`, `String`, `Date` or
  `Time`, optionally refined, as in `type Price = new Float > 0`. Wrapping a
  value has to establish the refinement, and unwrapping one gives it back.
- A newtype is distinct from its base type and from other newtypes, with the
  same representation. Generated code contains only the base value.
- `PatientId(5)` constructs; `PatientId(n) := id` deconstructs.
- A newtype is `equatable` if its base is. Ordering requires `deriving (comparable)` and a comparable base.
  Nominal values do not derive `number`; arithmetic and mathematical
  functions require explicit unwrapping. `deriving` supports only the
  declared built-in constraints, not arbitrary user-defined instances.
  Dimensional arithmetic is deferred.

## Dates and times

| Type | Meaning |
| --- | --- |
| `Date` | calendar date |
| `Time` | wall-clock time of day |
| `DateTime<Z>` | instant in time zone `Z` |
| `Duration` | exact length of time |
| `Period` | calendar amount in days, months and years |

- Date-times in different zones do not combine or compare. `to_zone`
  converts.
- Every date-time has a zone. A value read without one requires a zone from
  the contract, the inline schema or `assume_zone`.
- `Date` and `DateTime` do not compare.
- `DateTime + Duration` is exact. `+ Period` is calendar arithmetic; month
  arithmetic clamps to the last day of the month.
- A `Time` is a wall-clock time of day in whole seconds. Times compare in
  clock order; `hour`, `minute` and `second` take them apart. A time column in a
  file is a `Time` column. One that holds a fraction of a second, or 24:00:00, is
  an `unsupported-column-type` error; nothing is rounded.
- `Date ± days(n)` moves whole days; `Date ± months(n)` and `± years(n)` clamp
  to the month's last day. `Date - Date` is the `Int` number of days between.
  Dates compare in calendar order.
- Constructing a date-time from a wall-clock reading in a daylight-saving gap
  or overlap requires `nonexistent =` and `ambiguous =`.

## Constants

A constant is an expression that uses no data. Data is anything read from a
file or held in a table, and anything computed from it. Literals, arithmetic,
comparisons, `if`, `match`, vectors, records, enum values, dates and text are
constants when their parts are, and so are calls to library functions and to
the program's own functions, and names bound to constants. Rupam computes a
constant while it checks the program, with the results of
checked execution: `24 * 7`, `formats[1]` and `unit(1)` with
`unit(x) := "month"` are all constants. A number whose value the checker knows
exactly is one too.

These are not constants, although they use no data:

- a `Float` that targets can compute differently: `exp`, `log`, `log2`,
  `log10`, `^`, `round` to a number of digits, and `%` on `Float`;
- reductions such as `sum` and `mean`, windows, text with a format spec, and a
  parser given an enum type;
- `if`, `match` and `coalesce` that choose item by item over a vector;
- an expression that takes more than 100,000 evaluation steps. The count is the
  same on every machine.

A constant that is certain to fail is a static error, with the diagnostic that
checked execution gives. Evaluation is guarded, so a branch that is not taken
reports nothing:

```rupam
letters := ["a", "b"]
letters[3]
if (length(letters) > 2) letters[3] else "none"
```

The second line is `wrong-arguments` at `letters[3]`, and the third is `"none"`.
A function body reports nothing until a call gives it constants, and then the
error is at the call. Vectors of different constant
lengths are a type error, as under [lifting](#shapes-and-lifting). A failing expression
inside a table verb is not certain to fail, because the table can have no rows.

Generated programs keep the expression as written: `24 * 7` stays `24 * 7`. A
constant's value is printed only where the target needs it, as with a
`floor_date` unit.

A regex pattern (`str_detect`,
`matches()`), the text of `starts_with()`, `ends_with()` and `contains()`, a
`parse_date` format, a `floor_date` unit, the path a reader, a writer or
`absolute` takes, and each interpolated piece of a path must be constants;
anything else there is `needs-constant`. For the same reason `str_detect`,
`parse_date`, `floor_date` and `absolute` cannot be passed as function values.

A helper parameter used as a pattern, a `parse_date` format, a `floor_date`
unit or the whole path of `absolute` is a *constant parameter*. Its type is
marked `constant` in the signature, which is a property of the parameter, like
`?`, and not another type:

```rupam
has(x, p) := str_detect(x, p)
```

```text
has : (String, constant Regex) -> Bool
```

Each call must give a constant parameter a constant, and the call is where that
constant is checked: `has(name, r"^A")` and `has(name, "A")` are accepted, and
`has(name, other)` is `needs-constant` at `other`. A constant that is not valid
for its use, such as the format `"YYYY-mm-DD"`, is the error that the call written
in place reports. A helper that passes its own parameter on to a
constant parameter has a constant parameter too. A helper with a constant
parameter cannot be passed as a value, like `str_detect`; write
`fn(x) has(x, r"^A")`. The parameters of a function inside an expression are not
constant parameters. The path a reader or a writer takes, a piece of a path, and
the text of a selector still need a constant where they are written.

## Effects

Functions are pure. Reading and writing files, the clock and randomness are
effects and appear only at top level. `set_seed(seed: Int)` sets the host
random stream (see [Dialects](dialects.md#effects-and-portability)). Top-level
effects evaluate once, in source order. Pure functions capture their values;
no effect is repeated by lifting or inlining.

## Bindings

Values are immutable. `name := value` binds a name; a later binding of the same name
shadows it.
