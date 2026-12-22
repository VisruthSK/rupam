# Conformance cases

Each case is a fixture in `test/conformance`, and this page is generated from
them; `scripts/dev promote` updates it. [Conformance](conformance.md) says how
results are compared. A pending case is specified but not yet implemented.

## Syntax

### [Lexical rules](syntax.md#lexical-rules)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C214 | Date literal at the end of a line | a line that ends in a date literal, followed by another item | two items; the date literal ends the first | active |
| C239 | Semicolons end items | `a := 1; b := a + 1; b` on one line | `2`: `;` ends an item | active |

### [Literals](syntax.md#literals)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C93 | Digit separators and rest patterns | `1_00_000`, `1.234_56 == 1.23456`, `1e1_0`; `not x > 0`; `[..rest]` | valid literals, Boolean negation of comparison, valid rest-only pattern | active |
| C251 | Regex literal validated statically | `select(matches(r"[z-a]"))` | `syntax-error`: the class range runs backwards | active |
| C257 | Time literal | `t"09:30"` | a value of type `Time` | active |
| C258 | Unknown string escape | `"C:\data"` | `syntax-error` naming the escape problem | active |
| C260 | Path literal | `read_csv(p"conformance/data/sales.csv")` | the same table as `read_csv("conformance/data/sales.csv")`; the literal has type `Path` | active |
| C261 | Path interpolation computed statically | `name := "sales"; read_csv(p"conformance/data/{name}.csv")` | the sales table: the interpolated piece is known statically, so the input is resolved and locked | active |
| C263 | Backslash in a path | `read_csv(p"conformance\data\sales.csv")` | `syntax-error` with a mechanical fix rewriting the path to `p"conformance/data/sales.csv"` | pending |
| C264 | Escaped braces | `"a\{b\}"` | the string `a{b}`, with no interpolation | active |
| C265 | Unicode escape | `"caf\u{e9}"` | the string `café` | active |
| C266 | Escapes outside the set | `"a\bc"`, `"\x41"`, `"\065"` | `syntax-error`: only `\\ \" \' \n \t \r \{ \} \u{hex}` are escapes | active |
| C273 | Date interpolated with a picture | `"{day::DD/MM/YYYY}"` for years 2026 and 1 | `"04/07/2026"` and `"03/02/0001"`: a date picture pads the year to four digits | active |
| C275 | Time literal validated statically | `t"24:00"`, `t"9:30"` | `syntax-error`: a time is `hh:mm` or `hh:mm:ss` from `00:00` to `23:59:59` | active |

### [Grammar](syntax.md#grammar)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C94 | Formulas are rejected | `f := y ~ x` | `unsupported-feature`, not silent acceptance | active |
| C125 | Placeholder partial application | `map([1.234, 5.678], round(_, 2))` | `[1.23, 5.68]` | active |
| C142 | Not in | `x not in ys` and `not (x in ys)` over optional `x`, empty `ys` and `ys` containing `None` | identical results | active |
| C238 | Pipe into holes | `sub(a, b) := a - b`; `g := 10 \|> sub(_, _)`; `g(3)` | `7`: the piped value fills the first hole and the call is a function of the rest | active |
| C240 | Trailing commas | trailing commas in parameters, arguments, tuples, lists, records and patterns | `(3, [1, 2], 3)` | active |
| C290 | Unknown module import | `import dplyr` | `unknown-module`, not silent acceptance | active |

### [Precedence](syntax.md#precedence)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C146 | Chained comparisons | `0 < x <= 10` over `[0, 5, 10, 11]`; `1 < 2 > 0`; `1 == 1 == 1` | `[FALSE, TRUE, TRUE, FALSE]`; both others `syntax-error` | active |

### [Ranges and indexing](syntax.md#ranges-and-indexing)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C36 | Empty and reversed ranges | `1..0`; `1..5 \|> rev()`; `1:3` outside a selector | empty vector; `[5, 4, 3, 2, 1]`; `r-range` with fix `1..3` | active |
| C235 | Range spellings | `1..3`, `1<..3`, `1..<3`, `1<..<3` and the marked spellings `1=..=3`, `1=..3` | `[1, 2, 3]`, `[2, 3]`, `[1, 2]`, `[2]`; marked spellings are the same ranges | active |

### [Patterns](syntax.md#patterns)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C39 | Range match produces an enum | `match bmi { ..<18.5 => Under, 18.5..<25.0 => Healthy, 25.0.. => Over }` on a column | enum column; exhaustive without `_` | active |
| C127 | Match on several subjects | `match x, y { 0, _ => A, _, 0 => B, _, _ => C }` | exhaustive; selects per row | active |
| C143 | Optional match | `match? score { 90.. => "A", ..<90 => "B" }` over `[95, None, 10]` | `["A", None, "B"]`, type `String?` | active |

### [Settings](syntax.md#settings)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C226 | Setting inside a block | `{ set missing = skip; sum(xs) }` with xs `[1, None, 3]` | the block's setting is the lexical default inside the block: 4 | active |
| C227 | Setting ends with its block | `sum(xs)` after a block that ends with `set missing = skip` in it, xs `[1, None, 3]` | the block's setting expired at its closing brace: `missing-policy-required` | active |
| C228 | Helper keeps its body's setting | `totals(d) := { set missing = skip; d \|> summarize(t := sum(x)) }` called on x `[1, None, 3]` | the helper keeps its body's policy wherever it is called: t is 4 | active |
| C232 | Innermost policy wins | `summarize(m := { set missing = skip; mean(x) }, missing = error)` with x `[1, None, 3]` | the innermost lexical policy wins: the block's skip, not the verb's error, so m is 2.0 | active |

## Types

### [Inference](types.md#inference)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C01 | Scalar helper on a scalar | `square(x) := x * x; square(3)` | `9 : Int` | active |
| C41 | Helper instantiated at two types | `inc(x) := x + 1; (inc(2), inc(2.5))` | `(3, 3.5) : (Int, Float)` | active |

### [Inference core](types.md#inference-core)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C160 | Helper over a captured Int | `m := 3`, `f(x) := x * m`, then `f(2.5)` | `f : (Number) -> Number`; `7.5 : Float` | active |
| C161 | Number parameter | `f(x: Number) := x * 3`, then `f(2)` and `f(2.5)` | accepted; `6 : Int` and `7.5 : Float` | active |
| C162 | Type of a column helper | `center(x) := x - mean(x)` shown by `:type` | signature shows the column-shaped parameter and result | active |
| C222 | Extracted helper result presence | `filter(0.0 != extracted(a), missing = error)` where `extracted(a) := a * 0.0` and `a: Int?` | `a` is present after the filter, as when the call is inlined: a helper's result is missing only where a parameter its body requires is missing | active |
| C223 | Extracted helper argument promotion | `extracted(a, b) := a * b` called with `a: Int?` and `b: Float` | accepted: the `Int` argument promotes to `Float` as a numeric function argument, as `a * b` does inline | active |
| C224 | Extracted helper with a date parameter | `extracted(m2) := m2 + days(-315)` called with a `Date` | accepted: a parameter added to a `Duration` is `Date` or `Duration`, settled at each call, so the call is typed as the inlined `m2 + days(-315)` | active |
| C225 | Date and period instances of one helper | `back(d) := d - months(1)` called with a `Date` and with a `Period` | the `Date` call clamps to the end of the month and the `Period` call subtracts months, on the reference and every dialect | active |
| C391 | Extraction keeps Int arithmetic | `extracted(d, c, b) := d * c * b` called with two Int arguments whose product is outside the Int range and a Float | arithmetic-overflow, as when the product is written inline | active |
| C394 | A shared helper checks Int arithmetic | `square(x) := x * x` called on one Int whose square is outside the Int range | arithmetic-overflow on every target, as when the product is written inline | active |
| C396 | A helper passed as a value checks Int arithmetic | `map(xs, square)` where `square(x) := x * x` and a square is outside the Int range | arithmetic-overflow on every target | active |

### [Contextual requirements](types.md#contextual-requirements)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C59 | Helper inherits the missing policy | `avg(x) := mean(x)` then `summarize(m := avg(x), missing = skip)` for `[1,None,3]` | `2.0`; helper inherits policy | active |
| C60 | Helper filters then reduces an expression | `mean_active(data, x)` filters active then reduces x; call with `revenue - cost`, rows as `(active, revenue, cost)` = `(TRUE,100,60),(FALSE,200,20),(TRUE,300,250)` | `45.0`, not `90.0` or a length error | active |
| C61 | Helper replaces a column it reads | helper replaces `revenue` with `revenue * 2`, then averages the substituted `revenue - cost`, from `(100, 60)` | `140.0`: the expression reads the replaced column | active |
| C62 | Nested reduction stays in group scope | `center2(x) := x - mean(x); f(x) := mean(center2(x))` with x `[2.0,4.0]` | scalar `0.0`; nested reduction stays in group scope | active |
| C100 | Lexical policy against a verb policy | `set missing = skip; avg(x) := mean(x)` called in a verb with `missing = keep`, x `[1,None,3]` | lexical skip yields 2.0; helper with no lexical policy inherits propagate and yields None | active |
| C101 | Helper passed through a higher-order helper | pass contextual `mean_by` through a higher-order forwarding helper | deferred expression, group scope and policy requirements preserved; a parameter used both as a single value and reduced rejected with `shape-conflict` | active |
| C124 | Contextual helper through a higher-order helper | `center(x) := x - mean(x); apply(f, x) := f(x)` then `mutate(z := apply(center, value), by = group)` | same result as `mutate(z := value - mean(value), by = group)` | active |
| C291 | Helper drops a column its argument reads | helper selects `region` and `revenue`, then averages the substituted `revenue - cost` | `unknown-name` for `cost` | active |
| C335 | A helper that names a reduction, inside a verb | `center(x) := { middle := mean(x); x - middle }` in `mutate(..., by = group)` | the same values as `x - mean(x)`: a name inside the helper is evaluated per group | active |

### [Value types](types.md#value-types)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C252 | Regex value | `p := r"^[A-Z]{3}\d+$"` | `p : Regex`, usable wherever a pattern is | active |

### [Constraints](types.md#constraints)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C305 | Comparison in a helper | `earlier(a, b) := a < b` used on numbers, strings and dates | accepted: a comparison needs a comparable type, not a number | active |
| C306 | Mixed types in a comparison helper | `earlier(a, b) := a < b`; `earlier("a", 1)` | `type-mismatch`: both sides share one comparable type | active |

### [Shapes and lifting](types.md#shapes-and-lifting)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C02 | Scalar helper lifted over a column | `mutate(s := square(revenue))` | element-wise; `s : Float` | active |
| C37 | Vectors of different lengths | `[1, 2, 3] + [1, 2]` | type error: lifted vectors differ in length; no recycling | active |
| C63 | Vector attached by position | mutate using an independently materialised vector of the same length | rejected with `row-domain-mismatch`: equal length does not align a vector with the rows | active |
| C165 | Lifting over vectors | `square([1, 2, 3])` and `[1, 2] + [3, 4]` | `([1, 4, 9], [4, 6])`: functions and operators lift over vectors | active |
| C336 | A scalar library function as a value | `map([1, 0, -1], positive)` | `[1, None, None]` | active |
| C337 | A scalar helper that converts its argument, as a value | `half(x) := x / 2; map([1, 2], half)` | `[0.5, 1.0]`: only a helper that reduces its argument cannot be passed as a value | active |
| C338 | A helper that branches, over a vector | `size(x) := if (x < 0) -x else x; size([1, -2])` | `[1, 2]`: the body uses only scalar operations, so the function lifts element by element | active |
| C345 | A fallback over a vector | `coalesce([1, None], 0)` | `[1, 0]`, with no missing item left: `coalesce` and `??` lift over a vector | active |
| C346 | A condition over a vector | `x := [1.0, 5.0]; if (x > 2.0) x else 0.0` | `[0.0, 5.0]`: the condition chooses at each element and evaluates only the chosen branch there | active |
| C347 | A guard does not refine a reduction's input | `d \|> mutate(a := if (some(value)) mean(value) else 0.0)` over a column that can be missing | `missing-policy-required`: `mean` also reads the rows where the guard is false | active |
| C355 | Match over a vector | a `match` on ranges, applied to a number and to a vector | chooses at each element | active |
| C356 | Match over a vector with missing items | `match` with a `None` arm and `match?`, over `[1, None]` | the `None` arm answers for the missing item; `match?` leaves it missing | active |
| C357 | Match over several vectors | `match x, y` where one subject is a vector and the other a vector or a number | the subjects lift together | active |
| C358 | Reduction in an arm over a vector | a `match` arm with a guard that subtracts the mean of its subject | the mean reads the whole vector | active |
| C359 | One vector kept where another is present | `match? y { _ => x }` centred and squared, with and without missing items | only complete pairs are read; no policy is needed when nothing is missing | active |

### [Optional values](types.md#optional-values)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C03 | Lifting keeps a column optional | `mutate(s := square(cost))`, `cost : Float?` | `s : Float?` | active |
| C52 | Kleene logic | `FALSE and None`, `TRUE or None`, `TRUE and None`, `FALSE or None`, `not None` with Bool? operands | FALSE, TRUE, None, None, None | active |
| C53 | Presence predicates | `x == None`, `x != None`; `some(x)`, `none(x)` on `[1, None]` | comparisons rejected; predicates `[TRUE,FALSE]`, `[FALSE,TRUE]` | active |
| C55 | Presence test refines its branch | `if (some(x)) x + 1 else 0`, x is Int? | present Int; missing element becomes 0 | active |
| C166 | Optional vectors and optional items | `Some([1, 2, 3])` and `[1, None]` | `([Int]?, [Int?])`: a whole vector or None, and a vector whose items may be None | active |
| C167 | Annotated optional vector | `xs: [Int]? := None` and `ys: [Int]? := [1, 2]`, then `xs` | both accepted; `xs : [Int]?`, a vector or None | active |
| C241 | Present argument to an optional parameter | `f(x: Float?) := x ?? 0.0` called with `1.0`, `Some(2.0)` and `None` | `(1.0, 2.0, 0.0)`: a present argument meets an optional parameter | active |
| C339 | `match?` on a helper's parameter | `size(x) := match? x { v => if (v < 0) -v else v }` over a column that can be missing | `None` where the input is missing; over a required column the result stays required | active |
| C352 | The right side of `and` where the left is missing | `between(x: Int?) := x > 0 and x < 9`, applied to `None` and `3`, and `v > 0 or v < -2` over `[None, 6]` | `(None, TRUE)` and `[None, TRUE]`: a comparison that is missing does not prove its input present | active |
| C353 | A double negation in a filter | `filter(not (not (id > 3)))` | the rows where `id > 3`; generated R must not print `!!`, which unquotes | active |

### [Numbers](types.md#numbers)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C30 | Exact and approximate equality | `x == 0.3`, `x : Float`; `x ~= 0.3` | exact and approximate comparisons respectively; neither changes with binding extraction | active |
| C42 | Mixed Int and Float promote | `100 * 0.75`; `[1, 2.5]`; `if (TRUE) 1 else 2.5` | `75.0`; `[1.0, 2.5]`; `1.0`, all float elements/results | active |
| C43 | Largest exact Int promotes to Float | `i := 9_007_199_254_740_991; i * 1.0 - 9_007_199_254_740_990.0` | `1.0 : Float`; every Int promotes to Float exactly | active |
| C44 | Int overflow and out-of-range literals | maximum Int plus one; literal `9_007_199_254_740_992` | overflow; out-of-range literal error | active |
| C45 | Float overflow | `1e308 * 1e308` | arithmetic-overflow; never infinity or `None` | active |
| C50 | Approximate comparison is symmetric | `1.0 ~= 1.000000001` in both operand orders; `0.0 == -0.0` | TRUE in both approximate comparisons; exact TRUE for zero | active |
| C111 | Integer sum overflow in any order | integer sum `[MAX,1,-MAX]` and permutations | arithmetic-overflow in every order: the sum of magnitudes leaves the Int range | active |
| C285 | Equality compares vectors, tuples, records and variants by value | `==` and `!=` over equal and unequal vectors, tuples, records with reordered fields, and variants; a tuple searched for with `in` | one Bool per comparison; record fields compare by name | active |
| C343 | A product over a vector | `prod([2, 3, -4])` | `-24.0`, a `Float` even for `Int` input | active |
| C344 | A product too large for a Float | `prod([1e200, 1e200])` | `arithmetic-overflow`: a nonfinite result fails | active |
| C354 | Overflow behind a Bool or Int result | `filter(x * x > 1.0)` in a session, where a row holds `1e300` | `arithmetic-overflow`, as `mutate(y := x * x)` gives | active |
| C367 | Overflow at rows a guard excludes | `filter(c < 2 and c * 9007199254740991 > 5)` and `if (b < 10) b + 5 else 0`, where the arithmetic overflows only in rows the guards exclude | the rows and values, with no error | active |
| C368 | Overflow behind a comparison in a new column | `mutate(big := x * x > 1.0)`, where a row holds `1e300` | `arithmetic-overflow`: the comparison hides no infinite value | active |
| C369 | Overflow in a group no row asks for | a grouped `if (b < 10) sum(b) else 0`, where the sum overflows only in the group whose rows all take the other branch | the values, with no error; without `by`, some row asks for the sum and it is `arithmetic-overflow` | active |
| C372 | An overflow before a missing-value check | `mutate(w := Int(round(reading)) * 9007199254740991)`, then `mean(w)` with `missing = error`, where one row overflows and another is missing | arithmetic-overflow, from the earlier step | active |
| C388 | Negative zero from Int arithmetic | `Float(v * -1)` where `v` is the Int `0` | `[0.0]` on every target: an Int has no negative zero | only python-polars |

### [Refinement-aware exhaustiveness](types.md#refinement-aware-exhaustiveness)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C140 | Range match over a bounded column | `elevation` (four ranges over `[1, 3000]`) applied to a contract-bounded column, then to an unbounded one | first checks; second is `nonexhaustive-match` naming the uncovered intervals | pending |
| C158 | Overlapping range patterns | `match x { ..3500 => "small", 3500.. => "large" }` | `overlapping-patterns` naming `3500` | pending |
| C159 | Gap between range patterns | `match x { ..<3500 => "small", 3600.. => "large" }` | `nonexhaustive-match` naming the uncovered interval `3500..<3600` | pending |
| C194 | Earlier arm bounds a later one | `match v { ..<1.0 => 0.0, _ => log(v) }` called with `-3.0` | the arm after an unguarded half-line arm knows `v >= 1`, so `log` needs no proof: `0.0` | active |
| C196 | Bound makes a range match exhaustive | `filter(x >= 0) \|> mutate(b := match x { 0..<2 => 1, 2.. => 2 })` | the known bound makes the range match exhaustive | active |
| C197 | Unbounded range match | `mutate(b := match x { 0..<2 => 1, 2.. => 2 })` with no bound on `x` | negative values are uncovered: `nonexhaustive-match` | active |
| C360 | Bare patterns cover a present value | `match` on a `Bool?` with arms `TRUE`, `FALSE` and `None`, and on an `Int?` with ranges and `None` | exhaustive: a literal or range covers the present value | active |

### [Sign, interval and presence refinements](types.md#sign-interval-and-presence-refinements)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C25 | Guarded log | `if (x > 0.0) log(x) else None` | type-checks; `log` receives only positive values | active |
| C27 | Division by a column of unknown sign | `mutate(rate := cases / population)` on unknown population; locked population containing zero or all nonzero | pending domain obligation; zero fails; all nonzero accepted on explicit lock; filter or ratio works without snapshot proof | pending |
| C46 | Underflow to zero is not nonzero | `x := 1e-200 * 1e-200; 1.0 / x` | x is zero; divisor refinement not established, type error | active |
| C47 | Underflow is not positive | `exp(-1000.0)` | `0.0`, no positive refinement | active |
| C51 | Nonzero from exact comparison | `x != 0` and `zero := 0.0; x != zero`, x is `1e-300` | both TRUE, nonzero refinement from exact comparison to known zero | active |
| C99 | Comparison with a named zero | `zero := 0.0; x == zero` versus `x == 0.0`, including signed zero and tiny nonzero | identical exact results and refinements | active |
| C147 | Interval parameter | `p(x: Float in 0..1) := x`; `p(0.5)`, `p(1.5)`, `p(mean(probs))` where `probs` has contract bounds [0, 1] | 0.5; `refinement-required` naming (1, 1.5]; checks | pending |
| C148 | Interval shown as written | `Float in 0<..<1` written as a parameter and displayed by `:type` | displayed as written | pending |
| C177 | Bounds through arithmetic | `filter(x >= 1 and x <= 3) \|> mutate(r := 10 - x)` | bounds from the filter flow through arithmetic: `x in 1..3`, `r in 7..9` | active |
| C178 | Helper predicate refines | `big(v) := v >= 2`; `filter(big(x))` | the helper's proposition refines `x` exactly as `filter(x >= 2)` does | active |
| C179 | Relation tightens an interval | `filter(x < y and y < 1000)` | relation and interval tighten each other: `x <= 998` | active |
| C180 | Sum bound | `filter(x + y <= 5 and y >= 2)` | a sum bound with a column bound gives `x <= 3` | active |
| C181 | Residue classes | `filter(x % 2 == 1) \|> mutate(q := 6 / x, next := x + 1, r := x % 2)` | odd `x` is nonzero, so the division needs no proof; `next` is even and `r` is 1 | active |
| C182 | Division by zero | `3.0 / 0.0` | `refinement-required`: the divisor is known to be 0 | active |
| C183 | Square root of a negative | `sqrt(-4.0)` | `refinement-required`: the operand is known to be negative | active |
| C184 | Log of a nonpositive | `log(0.0)` | `refinement-required`: the operand is known not to be positive | active |
| C185 | Fractional power of a negative | `(-8.0) ^ 0.5` | `refinement-required`: a negative base with a fractional exponent | active |
| C186 | Requirement through nested helpers | `inverse(x) := { d := x - 1.0; 1.0 / d }`; `twice(y) := inverse(y + 1.0)`; `twice(0.0)` | the helper's requirement reaches through the local binding and the outer helper to the call: `refinement-required` | active |
| C187 | Call inside the domain | `inverse(x) := 1.0 / x`; `inverse(4.0)` | a call inside the domain is accepted: `0.25` | active |
| C188 | Refined alias | `type Probability = Float in 0..1`; `p(x: Probability) := x`; `p(1.5)` | `refinement-required` naming the alias's interval | active |
| C189 | Guard protects its arm | `match x { _ if x > 0.0 => log(x), _ => 0.0 }` called with `-1.0` and with an unguarded arm | the guard protects its arm: `0.0`; without it, `refinement-required` | active |
| C190 | Pending obligation over data | `mutate(q := 8.0 / x)` over data whose `x` is not proved nonzero | a pending obligation over the snapshot, not a type error; the values are computed | active |
| C193 | Group count is positive | `summarize(s := sqrt(-n()), by = x)` | `n()` is at least 1 in a group, so the operand is negative: `refinement-required` | active |
| C195 | Bound variable carries a requirement | `match v { n => log(n) }` called with `-1.0` | the bound variable carries the subject's requirement to the call: `refinement-required` | active |
| C236 | Comparison shorthand in a refinement | `type Negative = Float < 0`; `f(x: Negative) := x`; `f(1.0)` | `refinement-required`: `< 0` is `in ..<0` | active |
| C370 | A filter learns through a helper | `debt(b) := -b` and `above(a, b) := -1 + b > a`, then `filter(debt(c) < 0 and above(c, b))`, `sqrt(c)` and `sqrt(b - c)` | accepted: the filter proves `c` and `b - c` positive, as it does with both helpers written out | active |
| C390 | Zero times a column is zero | `1.0 / (0 * id)` over an Int column `id` | refinement-required: the divisor is exactly 0 | active |

### [Conversions](types.md#conversions)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C40 | Float to Int conversion | `Int(x)` with `x : Float` | type error: a Float is not known to be whole; `Int(round(x))` is accepted (C350) | active |
| C49 | Conversion out of the Int range | `Int(round(1e100))` | conversion-range error, not wrap or None | active |
| C272 | Generated code never captures a user's name | bindings named `subject`, `v`, `i`, `item`, `reduced_values` and `fallback_value` used inside `match`, `seq`, `in`, `sum` and `??`, and a path interpolated into a string | every expression sees the user's binding, and an interpolated path inserts its text unquoted | active |
| C284 | Printing rounds floats to 4 significant digits; interpolation keeps every digit | Print ordinary floats, the largest finite Float, and a variant containing a Float | `(0.3, "0.30000000000000004", 0.3333, 1.798e+308, Boxed(1.235))` | active |
| C380 | Explicit conversions | `Int` of each rounding, of a Bool and of an Int; `Float` of an Int and a Bool; `String` of a number and a Bool | whole values become Int, a Bool becomes 0 or 1, and String gives the display format | active |
| C381 | Whole columns convert | a rounded column, its sum with a whole number, and a Bool, converted in a later `mutate` | the checker remembers that the column is whole; missing stays missing | active |
| C382 | A column out of the Int range | `Int(round(reading * 1e20))` over a column | conversion-range error when the session evaluates it | active |
| C392 | Text of number columns | a Float column, its product with `1e-5`, and an Int column, each written as text in a `mutate` | the display format on every target | active |
| C393 | Converting a missing single value | `Int(round(parse_float_or_none("B")))`, and `Float` and `String` of `parse_int_or_none("B")` | `None` for each: a conversion keeps a missing value missing | active |

### [Records and rows](types.md#records-and-rows)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C12 | Columns of unrelated tables | columns of two unrelated tables combined in one `mutate` | type error | active |
| C79 | Table from records | `Table([{a = 1}, {a = 2.5}])` | table `{a:Float}`; unordered, no inferred uniqueness solely from construction | active |
| C137 | Table annotation and column order | helper annotated `(t: Table<{a: Int, b: String}>)` applied to a table whose columns are `b, a` | accepted; the result keeps the order `b, a` | active |
| C229 | Record alias as a schema | `type Customer = {customer_id: Int, name: String}` used as `read_csv(..., schema = Customer)` and as the annotation `Table<Customer>` | accepted: the alias means the same as the record type it names | active |
| C230 | Generic record alias | `type Keyed<K> = {customer_id: K, name: String}` used as `read_csv(..., schema = Keyed<String>)` | accepted: `customer_id` is read as `String` | active |
| C231 | Non-record alias as a schema | `type Id = Int` used as `read_csv(..., schema = Id)` | rejected: a schema is a record type, `wrong-arguments` | active |
| C233 | Annotated table parameter | `names(c: Table<{customer_id: Int, name: String}>) := c \|> select(name)` called on a read | the annotated table parameter is the same table as an unannotated one: the result is the selected table on every target | active |

### [Variants and enums](types.md#variants-and-enums)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C149 | Enum from data | `as_enum(island)` over values Torgersen, Biscoe, Dream, `None` | enum levels Biscoe, Dream, Torgersen; `None` kept; provisional until `:lock` | pending |
| C150 | Enum with many levels | `as_enum(x)` over 51 distinct values | enum of 51 levels with the `many-levels` warning | pending |
| C283 | A type parameter can stand for an optional type | `type Box<a> = \| Boxed(value: a)` matched with `Boxed(Some(v))` | `Boxed(Some(1.5))` and `Boxed(None)` are both `Box<Float?>` | active |

### [Newtypes](types.md#newtypes)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C34 | Joining different key types | `PatientId` joined against `HospitalId` | type error | pending |
| C95 | Newtype needs unwrapping | nominal Usd used in `log` without explicit unwrapping | type error; explicit base conversion works with positive refinement | pending |

### [Dates and times](types.md#dates-and-times)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C33 | Datetimes in different zones | `DateTime<"UTC">` compared with `DateTime<"Europe/Paris">` | type error | pending |
| C274 | Time values | `t"09:30"` and `t"23:59:59"` compared, sorted, taken apart with `hour`, `minute` and `second`, and interpolated | `t"09:30:00"`, `t"23:59:59"`, `TRUE`, `TRUE`, `23`, `59`, `59`, `"at 09:30:00"`, `[t"09:30:00", t"23:59:59"]` | active |
| C276 | Time column | `s \|> mutate(start := t"09:30")` | a table with a `Time` column `start` on every dialect; alpha.2 rejects it with `unsupported-column-type` | pending |
| C348 | A stored date beside a column | `start := d"2024-01-31"`, then `mutate(due := start + days(id), next := start + years(1), y := year(start))` | a stored date behaves in a table as the literal does | active |

### [Constants](types.md#constants)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C255 | Pattern must be a constant | `map(["a"], fn(p) str_detect("abc", p))` | `needs-constant`: the parameter of a function inside an expression is not a constant, so the pattern cannot be validated statically | active |
| C262 | Path piece that depends on data | `s \|> mutate(out := absolute(p"out/{region}.csv"))` | `needs-constant`: a piece that depends on data is not a constant | active |
| C279 | Constants through bindings | `part := "DD"; format := "YYYY-MM-{part}"; unit := "month"`, then `parse_date("2026-07-04", format)` and `floor_date(d"2026-07-04", unit)` | `(d"2026-07-04", d"2026-07-01")`: a name bound to a constant, and a string interpolating constants, are constants | active |
| C280 | A branch is not a constant | `floor_date(d"2026-07-04", if (TRUE) "year" else "month")` | `needs-constant`: a branch of `if` is not a constant, even when its condition is | active |
| C281 | Selector text through a binding | `prefix := "re"`, then `select(starts_with(prefix))` | the columns starting with `re`: `starts_with`, `ends_with` and `contains` take a constant, as `matches` does | active |
| C282 | A builtin that needs a constant is not a function value | `map([p"a.csv"], absolute)` | `needs-constant`: passed as a function, `absolute` would take its path as a parameter | active |
| C373 | A constant parameter | `has(x, p) := str_detect(x, p)` called with a regex and with plain text | each call checks its pattern; the results match the same `str_detect` calls written inline | active |
| C374 | The signature of a constant parameter | `has(x, p) := str_detect(x, p)` | `(String, constant Regex) -> Bool` | active |
| C375 | A constant parameter given data | `has(name, other)` where `other` is a column | `needs-constant` at the argument | active |
| C376 | A constant passed through two helpers | `starts_a(x, p) := has(x, p)` | the inner requirement becomes the outer one: `(String, constant Regex) -> Bool` | active |
| C377 | A helper with a constant parameter as a value | `apply(has, "abc", r"b")` | `needs-constant`: write `fn(x) has(x, r"b")` | active |
| C378 | Constant formats and units | helpers that take a `parse_date` format and a `floor_date` unit | the date is parsed with the format given at the call and floored to the unit given at the call | active |
| C379 | An invalid constant given to a helper | `day("2026-07-04", "YYYY-mm-DD")` where `day(x, f) := parse_date(x, f)` | the diagnostic that `parse_date` reports for that format, at the argument | active |

### [Effects](types.md#effects)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C91 | Seeded random draws | `set_seed(0)` then random draws in strict mode | no warning; repeated same-target locked run reproduces draws; cross-target stream equality not required | pending |

### [Bindings](types.md#bindings)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C87 | Helpers capture by value | `x := 1; f() := x; x := 2; f()` in script and REPL | 1; failed subsequent binding leaves session unchanged | active |
| C102 | Captured name against a new column | helper captures lexical `offset`; an earlier mutation adds column `offset` | captured reference remains lexical; explicit column reference sees added column; a genuinely ambiguous fresh name fails | active |
| C234 | Block that returns a helper | `total := { k := 0; fn(v) sum(v, missing = skip) + k }` called on `[1, None, 3]` and on `[1, 2]` | the binding generalises over the element presence of `v` as a helper does, and `k` is evaluated once: 7 | active |

## Missing values

[Missing values](missing.md)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C07 | Optional filter condition needs a policy | `filter(cost > 0.0)` | type error naming `cost`; accepted with `missing = skip` | active |
| C54 | Filter on an optional condition | filter optional x `[None, -1, 2]` by `x > 0`, `skip` vs `keep` | skip retains `[2]` and present positive type; keep retains `[None,2]` and optional positive type | active |
| C210 | Filter with missing as error | `filter(x > 0, missing = error)` with a missing `x` | the run fails with `missing-under-error` | active |
| C211 | Summary with missing as error | `summarize(s := sum(x), missing = error)` with a missing `x` | the run fails with `missing-under-error` | active |
| C307 | Summary that rejects a missing group | `summarize(n := n(), by = customer_id, missing = error)` over a missing key | `missing-under-error`, not a result without those rows | active |
| C308 | Count that rejects a missing key | `count(customer_id, missing = error)` over a missing key | `missing-under-error` | active |
| C309 | Distinct that rejects a missing key | `distinct(customer_id, missing = error)` over a missing key | `missing-under-error` | active |
| C310 | Grouped mutate that rejects a missing key | `mutate(n := n(), by = customer_id, group_missing = error)` over a missing key | `missing-under-error` | active |

### [Scope](missing.md#scope)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C57 | Grouped mutate with a missing key | grouped mutate x `[2,9,4]`, key `[A,None,A]`, `m = mean(x), y = x + 1, missing = skip` | m `[3.0,None,3.0]`, y `[3,10,5]`; three rows | active |
| C104 | Keeping a missing group | `summarize(m := mean(x), by = region, missing = skip, group_missing = keep)` with `(None,1),(None,None),(A,3)` | missing-region group retained with mean 1; A mean 3 | active |
| C105 | Skipping a missing group | grouped mutate with required x, missing grouping key and `group_missing = skip` | group-dependent result optional and excluded row None; row count unchanged | active |
| C206 | Grouping by a column named c | `mutate(g := mean(a), by = c, missing = keep)` grouped by a column named `c` | the session's checks never collide with a grouping column: each group's mean, missing where the group has a missing `a` | active |

### [Results](missing.md#results)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C340 | A reduction beside the vector it reads | `x - median(x)` and `median(abs(x - median(x)))` over `[1.0, 2.0, 4.0]` | `[-1.0, 0.0, 2.0]`, whose entries are all present, so the outer `median` needs no policy | active |
| C341 | A reduction beside a different vector | `x - median(y)` | `[Float?]`: `y` may be empty while `x` is not | active |
| C342 | Products per group | `prod(x, missing = skip)` per group, with a group that has no present value | a `Float` product per group, and `None` where no value is present | active |
| C349 | Counting a Bool vector with a missing item | `mean([TRUE, None], missing = skip)` and `sum([TRUE, None], missing = keep)` | `(1.0, None)`: a missing Bool stays missing when it is counted | active |
| C351 | Averaging integers with a missing item | `mean([1, None], missing = skip)` | `1.0`: converting a missing Int to Float leaves it missing | active |

## Tables

### [Verbs](tables.md#verbs)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C05 | Later mutate arguments see earlier ones | `mutate(a := revenue + 1.0, b := a * 2.0)` | `b` uses the new `a` | active |
| C06 | Mutate replaces a column in place | `mutate(revenue := revenue + 1.0)` | `revenue` replaced in place | active |
| C14 | Count of an empty table | `summarize(n := n())` on an empty table | one row, `n = 0`; with `by =`, zero rows | active |
| C17 | Distinct keeps one missing row | `distinct(x, missing = keep)` with several `None` | one `None` row; `n_distinct` counts it once | active |
| C70 | Distinct keeps only its columns | `distinct(id)` with rows `(1,40),(1,41)` | only id column, one row containing 1 | active |
| C107 | Groups fixed at verb entry | explicitly mutate grouping column then compute grouped mean | group membership fixed at verb entry | active |
| C168 | Rename | `rename(income := revenue)` | column renamed in place, values unchanged | active |
| C169 | Count | `count(region)` | one row per region with its row count `n : Int` | active |
| C242 | Later summaries see earlier ones | `summarize(total := sum(revenue), count := n(), average := total / count, spread := max(revenue) - average, by = region)` | later summaries see earlier ones as group values: North 400.0, 2, 200.0, 100.0 | active |

### [Column names](tables.md#column-names)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C09 | Unknown column with suggestions | `select(typo)` | unknown column, with suggestions | active |
| C10 | Binding and column with the same name | `revenue := 3.0` then `mutate(a := revenue)` on a table with `revenue` | ambiguity error; `$revenue` and `^revenue` accepted | active |
| C103 | Quoted reserved column names | `` mutate(`missing` := none(x), `by` := region, by = region) `` | output columns named missing and by; grouping uses input region; duplicate decoded output names rejected; formatter preserves required quotes | active |
| C237 | Column declared with = | `mutate(r = x + 1)` declares a column with `=` | `wrong-arguments` naming `:=` | active |
| C243 | Summary shadowing an input column | `summarize(revenue := mean(revenue), s := sum(revenue))` where revenue is also an input column | `ambiguous-name`: a later bare reference could be the input column or the earlier summary | active |
| C244 | Earlier summary and input column | `summarize(revenue := mean(revenue), twice := ^revenue * 2.0, raw := sum($revenue))` | `^` names the earlier summary and `$` the input column: 162.5, 325.0, 650.0 | active |
| C245 | Columns named by and missing | `mutate(by := region, missing := revenue * 2.0, top := max(revenue), by = region)` | `:=` declares columns named `by` and `missing` without quoting while `by = region` still groups | active |
| C246 | Helper and column with one name | a helper `revenue(x) := x` and a column `revenue` referenced bare in `mutate` | `ambiguous-name`: any binding of the name, not only a value, makes the bare name ambiguous | active |

### [Selectors and across](tables.md#selectors-and-across)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C08 | Selection by column range | `select(region:cost)` | inclusive range in schema order | active |
| C77 | Across with a selector | `mutate(across(starts_with("score_"), rescale))` | one checked expression per selected column, each keeping its name | active |
| C106 | Across within groups | `mutate(across(where(is_number), fn(x) x - mean(x)), total := score_a + score_b, by = year)` | the implicit selection excludes `year`; later arguments see the outputs | active |
| C113 | Selecting no columns | select no columns from a three-row table | zero columns, three rows, n() = 3 | only r-dplyr |
| C247 | Select by suffix | `select(ends_with("st"))` | the columns whose names end with `st`, in schema order | active |
| C248 | Select by substring | `select(contains("e"))` | the columns whose names contain `e`, in schema order | active |
| C249 | Select by regular expression | `select(matches(r"^c[a-z]+$"))` | the columns whose names match the regular expression, in schema order | active |
| C278 | Regex bound to a name in matches() | `first := r"^x$"`, then `s \|> select(matches(first))` | the column `x` only: the name stands for its pattern, not a column | active |
| C292 | Across with no matching column | `mutate(across(starts_with("missing_"), mean))` | a no-op | active |
| C293 | Across name collision | `mutate(across(score_a, (mean, sd), names = "score_b"))` | `duplicate-name` | active |
| C294 | Across reads the entry stage | `mutate(across([score_a, score_b], fn(x) x + score_a))` | both results read `score_a` as it was before the call | active |
| C295 | Across with several functions | `summarize(across(starts_with("score_"), (mean, max)), by = year)` | columns named `{col}_{fn}`, in column then function order | active |
| C296 | Across with a name template | `summarize(across([score_a, score_b], fn(x) max(x) - min(x), names = "{col}_range"), by = year)` | the template names the results of an anonymous function | active |
| C297 | Across names the function | `mutate(across([score_a], (mean, max), names = "{fn}_of_{col}"))` | columns `mean_of_score_a` and `max_of_score_a` | active |
| C298 | Repeated selection | `select(score_a, year:score_b, copy := score_a)` | `score_a` once, where it was first selected, and a renamed copy | active |

### [Keys and joins](tables.md#keys-and-joins)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C15 | Left join with missing keys | `left_join` with missing keys and unmatched rows | missing keys never match; right columns optional | active |
| C16 | Join with a duplicated non-key column | join with a duplicated non-key column | type error | active |
| C35 | Join on a non-key needs a relationship | `left_join` on a non-key without `relationship` | type error | active |
| C65 | Optional and required keys of one type | required `customer_id` joined to optional `customer_id` with `missing = skip` | compatible keys; a missing key never matches | active |
| C66 | One-to-one relationship with duplicates | `relationship = one_to_one` with duplicate matching keys | cardinality error before output | active |
| C67 | Coverage of a left join | left join with unmatched left order, `unmatched = error` | coverage error; unrelated unused right rows alone do not fail | active |
| C68 | Full join with differently named keys | full join with left key `customer_id` and right key `id`, right-only required keys 0, 3 and 2 | right-only keys are coalesced into `customer_id`; unmatched non-key columns are `None` | active |
| C69 | Replacing a key column | replace the right key by a constant, then join without a relationship | `join-relationship`: the replaced column is no longer a key | active |
| C126 | Lookup by key | `lookup(customers, customer_id = 7)` on a key, then on a non-key | a `{...}?` row; type error | active |
| C172 | Inner join | `inner_join` with a missing key and unmatched rows | only matched rows; a missing key never matches | active |
| C173 | Right join | `right_join` with an unmatched right row | every right row kept; left columns optional | active |
| C174 | Full join | `full_join` with a missing key and unmatched rows on both sides | every row of both tables; the key coalesced; a missing key never matches | active |
| C175 | Semi join | `semi_join` with a missing key | left rows with a match, left columns only | active |
| C176 | Anti join | `anti_join` with a missing key | left rows without a match, including the row whose key is missing | active |
| C203 | Literal key column | `mutate(customer_id := 1)` then `left_join` on `customer_id` against an `Int` key | accepted: the literal column is `Int`, the same type as the key | active |
| C212 | Relationship constrains matches only | `full_join(r, by = d, relationship = one_to_many)` where an unmatched left key repeats | accepted: the relationship constrains matching rows only | active |
| C213 | Many-to-one relationship violated | `left_join(r, by = d, relationship = many_to_one)` where a matched right key repeats | the run fails with `join-relationship` before output | active |
| C216 | Inner join coverage on the inputs | `inner_join` with `unmatched = error` where each side has a key the other lacks | join-keys: coverage is checked on the inputs, not on the matched rows | active |
| C217 | Inner join coverage of both sides | `inner_join` with `unmatched = error` where every left row matches but a right row does not | join-keys: an inner join needs coverage of both sides | active |
| C218 | Right join key type | `right_join` of an optional left key with a required right key, then `filter` on the key | the key takes the right key's type, so it is required and the filter needs no missing policy | active |
| C289 | Renaming a key column | rename the right key, then join on the new name without a relationship | the key survives the rename, so no relationship is needed | active |
| C300 | Join keys of different numeric types | `Int` key joined to a `Float` key | `join-keys`: keys are never promoted | active |
| C301 | Join on an optional key without a policy | `left_join` on an optional key with no `missing =` | `missing-policy-required` | active |
| C302 | Join that rejects missing keys | `left_join` with `missing = error` over a missing key | `missing-under-error` | active |
| C303 | Join takes no keep policy | `left_join` with `missing = keep` | `wrong-arguments`: a missing key never matches | active |
| C304 | Join under a file default | `set missing = skip`, then `inner_join` on an optional key | the join takes the lexical default | active |
| C446 | Lookup by a column that is not a key | `lookup(customers, name = "Ada")`, where nothing shows that `name` is a key | `not-a-key` | active |

### [Reshaping and combining](tables.md#reshaping-and-combining)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C74 | Duplicate pivot cell | `pivot_wider` duplicate id/level cell; explicit `values_fn = sum` | error without aggregation; sum with aggregation | active |
| C75 | Pivot levels from an enum | enum-derived levels Height, Weight, only Height observed | both output columns in declared order; missing Weight cell optional | pending |
| C76 | Pivot longer promotes values | `pivot_longer` over integer and float measurements | common Float with exact checked promotion | active |
| C78 | Row bind with different columns | row bind `{id:Int, x:Int}` with `{id:Int, y:Float}` | schema id:Int, x:Int?, y:Float?; missing cells added | active |
| C80 | Complete fills absent rows | complete January and March cases to months `1..3` | February row created with None; fill changes only new cells by default | active |
| C81 | Expand over enum levels | `expand` over known enum with an unobserved level and year `2025..2026` | complete Cartesian product, including unobserved level | pending |
| C170 | Pivot longer | `pivot_longer(cols = [x, y], names_to := k, values_to := v)` | one row per cell: the column name in `k`, its value in `v` | active |
| C171 | Pivot wider | `pivot_wider(names_from = k, values_from = v, levels = [a, b])` with an absent cell | one row per id; the absent cell is `None` | active |
| C208 | Duplicate pivot cell at run time | `pivot_wider(names_from = k, values_from = v, levels = [a, b])` where two rows share an id and a key | the run fails with `duplicate-pivot-cell` | active |
| C209 | Unlisted pivot level | `pivot_wider(names_from = k, values_from = v, levels = [a])` where a key is not a level | the run fails with `pivot-shape` | active |
| C440 | Duplicate pivot cell without a reduction | the same pivot without `values_fn` | `duplicate-pivot-cell` | active |
| C441 | Filling absent pivot cells | `values_fill = 0` where one cell is absent and another holds `None` | only the absent cell is filled | active |
| C442 | Pivot id columns | `id_cols =` naming some of the remaining columns, and naming none | one row per id combination; one row without ids | active |
| C443 | Pivot reduction over missing values | `values_fn = sum` over a value column that can be missing, with no policy | `missing-policy-required` | active |
| C444 | Row bind promotes Int to Float | bind a table whose `v` is `Int` with two whose `v` is `Float` | `v` is `Float`; every row of every table, with no key and no order | active |
| C445 | Row bind of incompatible columns | bind a table whose `v` is `Int` with one whose `v` is `String` | `type-mismatch` that names the column | active |
| C447 | Table from records with missing fields and bindings | records whose fields hold `None`, a date, a binding and a field order of their own | fields match by name, a field that holds `None` is optional | active |
| C448 | Records with different fields | `Table([{a = 1}, {b = 2}])` | `type-mismatch` that lists the first record's fields | active |
| C449 | Expand crosses the values of columns | `expand(site, month)` on two sites and two months | all four combinations, unique on both columns | active |
| C450 | Nesting keeps observed combinations together | `expand(nesting(site, month), year = [2020, 2021])` | each observed pair with each year | active |
| C451 | Expand over missing values | `expand(g, m, missing = skip)` where both columns can be missing | missing values leave each domain, and the output is present | active |
| C452 | Complete inside groups with fill | `complete(month = 1..3, by = site, fill = {cases = 0})` | each site has three months, and new cells hold 0 | active |
| C453 | Complete fills existing gaps on request | `complete(k, fill = {v = 0}, explicit = all)` where a retained cell is None | the retained None becomes 0 and the column is present | active |
| C454 | Complete retains rows its domains skip | `complete(m = 1..2, by = g, missing = skip)` where a row has no `g` | the row stays, and no combination is made from it | active |
| C455 | A domain that can be missing needs a policy | `expand(g, m)` where `g` can be missing | `missing-policy-required` | active |
| C456 | A supplied domain reads a binding named like a column | `complete(k = [^k, 1], fill = {v = n})` beside a binding `k` | the binding supplies the value | active |
| C457 | A pivot fill reads a binding | `pivot_wider(..., values_fill = n)` | absent cells hold the binding's value | active |

### [Reading and writing](tables.md#reading-and-writing)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C28 | NaN in a float column | source file with NaN in a float column | read as `None` | pending |
| C29 | Infinity in a float column | source file with infinity in a float column | read fails | pending |
| C86 | CSV fields that are empty or malformed | malformed numeric CSV field; quoted empty text; unquoted empty field; large exact integer | schema error; present empty string; None; exact integer | pending |
| C112 | Empty strings and missing values in CSV | write/read required empty string and optional None to CSV | quoted empty string stays present; unquoted empty remains missing | pending |
| C201 | Declared column with only empty cells | `read_csv(..., schema = {id: Int, score: Int?})` where every `score` cell is empty | accepted: an empty cell parses as any declared type, so `score : Int?` holds only missing values | active |
| C202 | Declared schema with no rows | `read_csv(..., schema = {id: Int, when: Date})` on a file with a header and no rows | accepted: with no values every column parses as declared; an empty `{id: Int, when: Date}` table | active |
| C267 | Absolute path | `absolute(p"data/sales.csv")` in a project at `C:/work/survey` | `"C:/work/survey/data/sales.csv"`: `/` separators, symbolic links not followed, the file need not exist | pending |
| C268 | Input that cannot be found | `read_csv(p"conformance/data/sale.csv")` | `unreadable-input` naming the path as written, the resolved path, the root, and the closest existing name `sales.csv` | active |
| C269 | Root is the project, not the working directory | a program in `analysis/` of a project reading `p"data/sales.csv"` | reads `data/sales.csv` under the directory holding `rupam.toml`: in the REPL and `rupam run` from any directory, and in the generated script run from inside the project | pending |
| C389 | Declared text is read exactly | a CSV column declared `String` that holds `1.5` and `nan` | the exact text `nan`, not a missing value | pending |

### [Order](tables.md#order)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C18 | Sort then take the head | `arrange(desc(v), id) \|> slice_head(n = 5)` with unique `id` | five largest, ties by `id` | active |
| C19 | Head of an unordered table | `slice_head(n = 5)` on an unordered table | type error | active |
| C38 | String order is byte order | `arrange(name)` on mixed-case strings | byte order | active |
| C71 | Lag over tied rows | `arrange(month)` with tied months, then `lag` | `unordered-slice` when the data is checked | active |
| C72 | Lag ordered within groups | local `order_by = month` with unique `(patient, month)` and `by = patient` | `lag` computed within each group, results in the original rows | active |
| C73 | Order survives filter and select | filter after a total order, remove the sort column, then `lag` | the order still holds; nothing is sorted again | active |
| C108 | Slice with ties dropped, tie inside | `slice_min(score, n = 2, ties = drop)` with scores `[1, 1, 2]` | accepted: the tie does not cross the cutoff | active |
| C121 | Lag within entry groups | `mutate(patient := id, previous := lag(value, order_by = month), by = patient)` with unique `id` and tied months | `unordered-slice`: ties are judged in the groups as of entry, so the new unique `patient` does not hide them | active |
| C311 | Head of a sorted table without ties | `arrange(a) \|> slice_head(n = 2)` where nothing proves `a` unique | accepted: the session checks the data and finds no ties | active |
| C312 | Head of a sorted table with ties | `arrange(d) \|> slice_head(n = 1)` where two rows share `d` | `unordered-slice` when the data is checked | active |
| C313 | First within groups | `arrange(a) \|> summarize(f := first(a, missing = keep), by = d)` | accepted: only rows of one group must not tie | active |
| C314 | Order survives removing its sort column | `assert_key(a) \|> arrange(a) \|> select(d) \|> slice_head(n = 2)` | accepted: the order was proved before `a` was removed | active |
| C315 | Sorted output with ties | `arrange(d)` where two rows share `d` | sorted by `d`; tied rows compare as a set | active |
| C316 | Lag over a total order | `arrange(month, id)` with unique `id`, then `lag` | `lag` follows the sorted rows | active |
| C321 | Lag on an unordered table | `lag(value)` with no `arrange` and no `order_by` | `unordered-slice` | active |
| C323 | Slice with ties dropped, tie at the cutoff | `slice_min(score, n = 2, ties = drop)` with scores `[1, 2, 2]` | `unordered-slice`: which tied row to keep is not decided | active |
| C325 | Slice with a tie-breaker | `slice_min(score, n = 2, ties = drop, order_by = desc(id))` with scores `[1, 2, 2]` | `order_by` decides between the tied rows | active |
| C326 | Slice keeps ties by default | `slice_max(score, n = 1)` with scores `[1, 2, 2]` | both rows tied at the cutoff | active |
| C327 | Slice by group | `slice_max(month, n = 1, by = patient)` | the last visit of each patient, unordered | active |
| C328 | Slice on missing values, skipped | `slice_max(value, n = 5, missing = skip)` with one missing value | the row with a missing value is left out | active |
| C329 | Slice on missing values, kept | `slice_min(value, n = 5, missing = keep)` with one missing value | missing values come last | active |
| C330 | Slice on missing values without a policy | `slice_min(value, n = 1)` over a column that can be missing | `missing-policy-required` | active |
| C331 | Head within groups | `arrange(month, id) \|> slice_head(n = 1, by = patient)` | the first row of each patient, in the order of the table | active |
| C332 | Slice by text, descending | `slice_max(name, n = 2)` over mixed case text | byte order in every dialect | active |

## Standard library

### [Reductions](stdlib.md#reductions)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C13 | Sum of an all-missing group | `summarize(s := sum(x), missing = skip)` on an all-missing group | `None : Float?` | active |
| C56 | Sums of empty and missing vectors | `empty: [Int] := []; sum(empty)`; `sum([None,None], missing = skip)` with Int? elements; `sum([0,0])` | None, None, 0; nonempty known-present sum is present | active |
| C138 | Distinct count with missing values | `n_distinct([1, 2, None, None])` under `keep` and `skip` | 3 and 2, both `Int` | active |
| C139 | First and last with missing values | `first`/`last` of `[None, 10, 20]` and `[10, 20, None]` under `keep` and `skip` | first: `None`/10 under keep, 10/10 under skip; last: 20/`None` under keep, 20/20 under skip | active |
| C157 | Count and proportion of a condition | `summarize(count := sum(cost > 0.0), proportion := mean(cost > 0.0), missing = skip)` | `Int` count and `Float` proportion of `TRUE` | active |
| C350 | A statistic defined from others | `mad([1.0, 2.0, 4.0])`, rounded | `1.48`, the scaled median absolute deviation; no compiler rule names `mad` | active |

### [Transforms](stdlib.md#transforms)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C11 | Standardize reads the whole column | `standardize(revenue)` | whole-column; `Float?` | active |
| C58 | Standardize with missing values | `standardize([2.0,None,4.0], missing = skip)` | `[-0.70710678,None,0.70710678]` | active |
| C317 | Lead, offset and default | `lead(value, n = 2, default = 0, order_by = desc(month))` per patient | descending order; rows past the end take the default, missing values stay missing | active |
| C318 | Row numbers | `row_number(order_by = [month, desc(id)])` over the table and `row_number(order_by = month)` per patient | positions from 1 in the given order | active |
| C319 | Lag inside an expression | `value - lag(value, order_by = month)` per patient, and `lag` in a `filter` | the change since the previous row; `None` for the first | active |
| C320 | Lag ordered by a column that can be missing | `lag(id, order_by = value)` where one `value` is missing | the row with a missing `value` comes last | active |
| C322 | Lag in a helper | `change(x, when) := x - lag(x, order_by = when)` used per patient | the helper reads its columns in the given order | active |
| C333 | Lag of a lag | `lag(lag(id, order_by = month), order_by = month)` per patient | the id two rows earlier; `None` for the first two | active |
| C458 | Rank with each way to break ties | `rank(x)` with `ties = average`, `min`, `max` and `dense` on `[3, 1, 3, 7]` | average is Float, the rest are Int | active |
| C459 | Rank under a missing policy | `rank(x, missing = skip)` and `missing = keep` where one `x` is missing | skip ranks the present rows, keep leaves the whole column missing | active |
| C460 | Cumulative sums under a missing policy | `cumsum(x, order_by = id)` under `skip` and `keep` where one `x` is missing | skip continues past the gap, keep stays missing from it on | active |
| C461 | Cumulative mean within groups | `cummean(y, order_by = desc(o))` with `by = g` | each group averages from its own last row back, in the original rows | active |
| C462 | A cumulative sum needs an order | `cumsum(x)` on rows with no order | `unordered-slice` | active |
| C463 | A cumulative sum of Int is checked | `cumsum(x, order_by = id)` past the largest Int | `arithmetic-overflow` | active |
| C464 | Rank text by its bytes | `rank(s)` on `["b", "B", "é", "a"]` | uppercase first, accented letters last | active |

### [Numbers](stdlib.md#numbers)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C31 | Rounding half to even | `round(2.5)`, `round(-0.5)` | `2.0`, `-0.0` | active |
| C48 | Powers and their domain | `2 ^ (-3)`, `(-2) ^ 3.0`, `0 ^ 0`, `(-2) ^ 0.5`, `0 ^ (-1)` | `0.125`, `-8.0`, `1.0`, domain type error, domain type error | active |
| C191 | Safe ratio and positive | `mutate(r := ratio(y, x), p := positive(x))` | `ratio` is `None` for a zero divisor and `positive` for a nonpositive value; `p in 1..` | active |
| C192 | Safe helpers have no requirement | `fine(x) := ratio(1.0, x)`; `fine(0.0)` | safe helpers have no domain requirement: `None` | active |
| C207 | Parallel minimum and maximum | `mutate(lo := pmin(a, b), hi := pmax(a, b))` with `b : Int?` | element-wise and lifted over presence: missing where `b` is missing, with no missing policy | active |
| C299 | Rounding a column to digits | `mutate(x := round(x / 3, 2))` over a column | each value rounded to two decimals on every dialect | active |

### [Parsing](stdlib.md#parsing)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C155 | Date parsing | `parse_date("04/07/2026", "DD/MM/YYYY")`, `parse_date_or_none("2026-07-04x", "YYYY-MM-DD")` | `d"2026-07-04"`, `None` | active |
| C287 | Text that is not a date is a static error | `parse_date("2026-02-30", "YYYY-MM-DD")` | `parse-failure` statically, on every target | active |
| C288 | Invalid text becomes None only on request | `parse_date(x, "YYYY-MM-DD", invalid = none)` and `parse_date_or_none(x, "YYYY-MM-DD")` over valid and invalid text, one handled with `match` | the date where the text is valid, and `None` or the fallback where it is not | active |
| C383 | Number and Bool parsers | `parse_int`, `parse_float` and `parse_bool` on constants, and their `_or_none` aliases on text that does not parse | the values; `None` for a fraction, a space, a value outside the Int range, an infinite value and lowercase `true` | active |
| C384 | Parsing number and Bool columns | the `_or_none` parsers over text columns with invalid text and a missing value | invalid text and missing text are both missing in the result | active |
| C385 | Invalid number text in a column | `parse_int(whole_text)` where a row holds `x` | parse-failure when the session evaluates it | active |
| C386 | Invalid constant number text | `parse_int("12.5")` | parse-failure statically | active |
| C387 | Valid number text in a column | `parse_int`, `parse_float` and `parse_bool` over rows that all parse | the values, and missing text stays missing | active |

### [Missing values](stdlib.md#missing-values)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C04 | Coalesce removes missingness | `mutate(s := coalesce(cost, 0.0))` | `s : Float` | active |
| C141 | Coalesce operator | `income ?? income2 ?? 0.0` with `income2` failing where `income` is present | no failure; result `Float`; `revenue ?? 0.0 > 1.0` parses as `(revenue ?? 0.0) > 1.0` | active |

### [Strings](stdlib.md#strings)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C204 | Literal prefix and suffix | `filter(str_starts(name, ".") or str_ends(name, "."))` | the prefix and suffix are literal text, not patterns: only `.hidden` and `end.` match | active |
| C215 | Unicode case mapping and trimming | `str_to_upper`, `str_to_lower` and `str_trim` on non-ASCII text | full Unicode case mapping, with final sigma, and trimming of Unicode white space only | active |

### [Regex](stdlib.md#regex)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C250 | Pattern validated statically | `filter(str_detect(region, r"(?=N)"))` | `syntax-error` before anything runs: lookaround is not in the regex dialect | active |
| C253 | Regex dialect on every target | `mutate(digit := str_detect(code, r"^\d$"), one := str_detect(code, r"^.$"))` | `\d` is the ASCII digits and `.` one code point on every target: `٣` is not a digit, `é` is one character | active |
| C254 | End anchor is the end of the string | `[str_detect("a\n", r"a$"), str_detect("\n", r"^$"), str_detect("a", r"a$")]` | `[FALSE, FALSE, TRUE]`: `$` does not match before a final newline | active |
| C277 | Regex bound to a name in str_detect | `digits := r"^\d+$"`, then `str_detect("2026", digits)` and `str_detect("20x6", digits)` | `(TRUE, FALSE)`: the name stands for its pattern | active |
| C400 | A plain string matches exactly that text | `str_detect("3x5", "3.5")` and other text with regex punctuation | `"..."` is plain text and `r"..."` is a pattern | active |
| C401 | Plain text in matches() | `select(matches("a.b"))` over columns `a.b` and `axb` | only the column whose name holds exactly that text | active |

### [Dates and times](stdlib.md#dates-and-times)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C32 | Month arithmetic clamps | `d"2026-01-31" + months(1)` | `d"2026-02-28"` | active |
| C152 | Calendar arithmetic | `d"2024-02-29" + years(1)`, `d"2026-03-31" - months(1)`, `d"2026-03-01" - days(1)` | `d"2025-02-28"`, `d"2026-02-28"`, `d"2026-02-28"` | active |
| C153 | Date differences and comparison | `d"2026-03-10" - d"2026-01-01"`; `d"2026-01-01" < d"2026-02-01"` | `68`; `TRUE` | active |
| C154 | Weekday, day of year and week floor | `wday`, `yday`, `floor_date(_, "week")` of `d"2026-01-01"` | `4`, `1`, `d"2025-12-29"` | active |
| C156 | Date column with missing values | date column with a missing value: `mutate(later := when + months(1), gap := when - d"2026-01-01")` | per-row clamped dates and day counts; missing stays `None` | active |
| C205 | Conditional between dates | `mutate(due := if (flag) d"2009-11-13" else d"2027-01-23")` | a conditional between Date values: `due : Date`, chosen row by row | active |
| C270 | Date format checked statically | `parse_date("Jan 2026", "MMM YYYY")`, `"dd/mm/yyyy"`, a format without `DD`, or a format that is not a literal | `wrong-arguments`: a date format names `YYYY`, `MM` and `DD` once each and is written as a string | active |
| C271 | Date format with literal characters | `parse_date("2026%07%04", "YYYY%MM%DD")`, `parse_date_or_none("2026-02-30", "YYYY-MM-DD")` | `d"2026-07-04"`, `None`: characters other than the fields match themselves, and impossible dates are `None` | active |
| C286 | Dates outside years 0001 to 9999 are capability errors | `d"9999-12-31" + days(1)` | `dialect-capability`: dates run from 0001-01-01 to 9999-12-31 | active |

### [Vectors](stdlib.md#vectors)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C92 | Map and reduce | `map([1,2,3], fn(x) x * 2)`; `reduce([1,2,3],0,fn(a,x) a+x)` | `[2,4,6]`; 6; ordinary host higher-order lowering permitted | active |

## Contracts

### [Physical and nominal types](contracts.md#physical-and-nominal-types)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C83 | Contract entity keys | contracted entity keys patients.id and hospitals.id; visits.patient_id foreign key to patients | patient and hospital nominal domains incompatible; visits key shares patient domain | pending |
| C84 | Enums from two contracts | two contract enums with equal labels; explicit shared enum annotation | independent domains initially incompatible; shared validated declaration permits combination | pending |

### [Validation](contracts.md#validation)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C20 | Missing value in a required contract column | contracted source with `None` in a required column | validation fails before output | pending |
| C21 | Contract range is not enforced | `range: [0, 100]` with a value of 101 | no failure | pending |
| C82 | NaN in a required contract column | required contracted float with NaN; conditional assertion `not active or population > 0` | requiredness fails after normalisation; no unconditional positive refinement | pending |
| C109 | Validation fractions with missing predicates | validate predicates `[TRUE,FALSE,None,None]`, `[None,None]`, empty under skip | counts 1/1/2 and fraction 0.5; all unknown and empty yield undefined fraction, thresholds not applied | active |
| C465 | Each check has its own failure fraction | `validate(id > 1, id > 2, stop_above = 0.4)` on ids 1 to 4 | `validation-failed` for `id > 2` alone | active |
| C466 | An unknown row leaves the fraction undefined under keep | `validate(ok, missing = keep, stop_above = 0)` where two rows are missing | the rows pass through and no threshold applies | active |
| C467 | An unknown row fails before the thresholds under error | `validate(ok, missing = error, stop_above = 0)` where two rows are missing | `missing-under-error` | active |
| C468 | A check that can be missing needs a policy | `validate(ok)` where `ok` is a `Bool?` | `optional-condition` | active |

## Dialects

### [Dialect modules](dialects.md#dialect-modules)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C259 | Bindings named like host builtins | `float := 2.0; sum := 3.0; filter := 1.0; mean([1.0, 2.0]) + float + sum + filter` | `7.5` on every target: a binding never shadows a name the generated code relies on | active |

### [Lowering](dialects.md#lowering)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C26 | Match lifted over a column | user function with `match` lifted over a column | native code, no callback | active |

### [Checks and adapters](dialects.md#checks-and-adapters)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C122 | Lock does not prove a floating sum | `1.0 / sum([1e16, 1.0, -1e16])` under a lock that observed a nonzero sum | the divisor check remains in generated code | pending |

### [Strict mode](dialects.md#strict-mode)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C88 | Inferred CSV schema in strict mode | inferred CSV in strict REPL; strict standalone export | exploration succeeds; export needs explicit schema or explicit full-snapshot schema commitment | pending |
| C114 | Random-dependent obligation after preview | random-dependent key or nonzero assertion after successful preview | no snapshot proof; the obligation is reported and blocks a strict export | pending |

### [Foreign imports](dialects.md#foreign-imports)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C98 | Foreign declarations in strict mode | foreign declaration in strict mode; non-strict foreign return of incompatible representation | strict rejection; return-boundary error in non-strict mode | pending |

### [Target programs](dialects.md#target-programs)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C96 | Proved obligations emit no checks | a proved key, bounds, promotion or overflow obligation in deterministic locked analysis | no redundant assertion or lock verification in emitted analysis | pending |

## Tooling

### [REPL](tooling.md#repl)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C24 | Unfinished stage in the REPL | unfinished `mutate(z := fn(` | prefix checks and previews; unfinished stage never runs | pending |

### [Probes](tooling.md#probes)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C118 | Probe on an unfinished pipeline | probe on incomplete pipeline and restricted derived data | completed prefix completion; no unfinished execution, restricted values hidden | pending |

### [Diagnostics](tooling.md#diagnostics)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C163 | Unknown helper in a pipe | `t \|> make_key(trip)` where `make_key` is undefined | `unknown-name` for `make_key`, not for `trip` | active |

## Session

### [Language and dialect](session.md#language-and-dialect)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C144 | Changing target after a write | `:target python-polars` after a `write` in an R session | no rewrite of the file; R-specific evidence discarded; values re-established only on demand | pending |

### [Saving](session.md#saving)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C136 | Saving a session | `save` after defines, replacements and a removal | canonical `.rp` in dependency order that checks to the same schemas | pending |
| C164 | Saving one binding | session explores several bindings, then saves `result` | saved source and exports contain only `result` and its dependencies | pending |

### [Inspection taps](session.md#inspection-taps)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C145 | Taps in a pipeline | pipeline with `!view()` and `!hist(revenue)` taps, then `:save` | taps run once in pipeline order, leave the value unchanged and are absent from saved source | pending |

### [Evidence and locking](session.md#evidence-and-locking)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C90 | Input changes during analysis | input changes between verification and reading during Rupam analysis | use the pinned snapshot or report a consistency error before export | pending |
| C115 | Pivot levels discovered from data | discover pivot levels B,A in full exploration without explicit levels | provisional A,B schema; explicit lock commits; changed levels require relock and downstream check | active |
| C116 | Inferred source schema | source schema discovery accepted by explicit lock | no manual schema declaration needed; inferred schema remains provisional before acceptance | pending |
| C117 | Proofs do not cross targets | R proves an obligation through floating reduction, Python not evaluated | R proof cannot discharge Python obligation | pending |
| C120 | Proofs do not cross snapshots | unknown domain in a generic helper instantiated on two different snapshots | successful proof for first cannot justify second; second rechecks | pending |

## Agents

### [Session model](agent-interface.md#session-model)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C132 | Redefined dependency | `define` an item, redefine a dependency | dependant reported stale; old revision still served to an open result handle | pending |
| C135 | Forked session | `fork`, define in the fork, `context` on both | original session unchanged | pending |

### [Effects](agent-interface.md#effects)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C133 | Write without its effect | evaluate `write_csv` without passing its effect set | rejected; nothing written | pending |

### [Data exposure](agent-interface.md#data-exposure)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C23 | Restricted column stays hidden | restricted column | absent from previews, viewer, diagnostics, output | pending |
| C85 | Values derived from a restricted column | restricted column renamed, copied, aggregated | derived restricted values omitted from viewer, diagnostics and output | pending |
| C134 | Paging a restricted column | `page` of a table with a restricted column at `rows` exposure | column absent; omission reported | pending |

### [Diagnostics as data](agent-interface.md#diagnostics-as-data)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C129 | Missing-policy decision over the protocol | `filter(cost > 0.0)` with optional `cost` through the session protocol | `optional-condition` with a decision whose options are `missing = skip` and `missing = keep`, each with its schema consequence | pending |
| C130 | Unknown column fix | `select(body_mas)` | `unknown-column` with a fix to `body_mass` | active |

### [Holes](agent-interface.md#holes)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C128 | Hole in a summary | `penguins \|> summarize(m := todo, by = species)` | checks; hole reports numeric type, group scope and candidates including `mean(body_mass)`; `run` and `compile` refuse | pending |

### [R idioms](agent-interface.md#r-idioms)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C131 | R idioms | `mean(x, na.rm = TRUE)`; `t %>% filter(x > 1)`; `NA` | `r-na-rm` decision; `r-pipe` fix; `r-na` fix | pending |
| C151 | British spelling | `summarise(n := n())` | parsed and formatted as `summarize(n := n())` | pending |

## Projects

### [Locks](projects.md#locks)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C22 | Input changed after validation | input changed after validation | Rupam refuses to compile or run under the stale lock; standalone code performs no verification; relock and recompile | pending |
| C89 | What invalidates a lock | change input data, contract, dependency or compiler fingerprint; edit program text without changing lock requirements | Rupam rejects the changed lock fingerprint; text-only edits keep the lock; the old manifest retains its original fingerprints | pending |

## Guarantees

### [Control flow](guarantees.md#control-flow)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C64 | Guarded conversion | guarded whole conversion of `[None,2.0]`; inactive elements of a well-typed guarded branch | `[0,2]` for `if (some(x)) Int(round(x)) else 0`; no failure from inactive elements | active |
| C110 | Overflow in an inactive branch | fully inactive conditional branch containing integer sum of `[MAX,1]` | no overflow; if any row selects branch, full-group sum runs and fails | active |
| C119 | Reduction inside a conditional | `if (flag) mean(x) else 0.0` for group x `[2.0,4.0]`, flag `[TRUE,FALSE]` | `[3.0,0.0]`; full-group reduction, not selected subset | active |
| C123 | Reduction inside coalesce | `mutate(r := coalesce(x, mean(y)), by = g)` | `mean(y)` runs only in groups with a missing `x`, over all of that group's `y` | active |

### [Execution](guarantees.md#execution)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| C198 | Overflow check in a bound table | `a := s \|> mutate(y := x + x)` over `[MAX, 1, 1]`, then `a \|> select(g)` | arithmetic-overflow: a check in a bound table still runs when a later table reads it | active |
| C199 | Key check in a bound table | `k := s \|> assert_key(id)` over ids `[1, 1, 2]`, then `k \|> select(v)` | not-a-key: a key check in a bound table still runs when a later table reads it | active |
| C200 | Coverage check in a bound join | left join with an unmatched left row and `unmatched = error` bound as `j`, then `j \|> select(customer_id)` | join-keys: a coverage check in a bound table still runs when a later table reads it | active |
| C219 | Pivot check before join check | `pivot_wider` that produces a duplicate cell, followed by a join with `unmatched = error` | duplicate-pivot-cell: the pivot's check fails first, even though the join's coverage check reads the failed pivot | active |
| C220 | Filter check under an empty join | `filter(..., missing = error)` on a missing condition, followed by `semi_join` with an empty table | missing-under-error: the filter's check runs even though the join's result is empty | active |
| C221 | Check covers every row of its stage | `mutate` that overflows `Int` in a row a later `filter` drops | arithmetic-overflow: a check covers every row of its stage, whatever later stages keep | active |
| C324 | Text order does not depend on the locale | `name < "a"` and `"B" <= "{b}"` over mixed case and punctuation | byte order in every dialect: upper case, then `_`, then lower case, then `{` | active |
| C334 | Comparison of computed numbers in mutate | `mutate(low := 1.0 * -1.5 <= -2.5, big := customer_id * 2.0 > 2.0)` | Bool columns; only a Float result is checked to be finite | active |
