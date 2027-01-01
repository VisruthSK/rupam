# Conformance cases

Each case is a fixture in `test/conformance`, and this page is generated from
them; `scripts/dev promote` updates it. [Conformance](conformance.md) says how
results are compared. A pending case is specified but not yet implemented.

## Syntax

### [Lexical rules](syntax.md#lexical-rules)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| curly-quotes-outside-text | Curly quotes | `x := “a”` | `syntax-error` that names the character and the plain quote | active |
| date-literal-ends-line | Date literal at the end of a line | a line that ends in a date literal, followed by another item | two items; the date literal ends the first | active |
| hidden-character-in-comment | Hidden character in a comment | a comment that holds U+2066 | `syntax-error` at the character | active |
| hidden-character-in-string | Hidden character in a string | a string that holds U+202E as it is | `syntax-error` at the character, which says to write it as an escape | active |
| keyword-field-before-brace | Field named `match` as the subject of a `match` | `match d.match { ... }` | the word after the dot is the field | active |
| keyword-field-in-select | Fields named by keywords in `select` | `select(kind := owner.type, stop := owner.end)` | any keyword is a field name after a dot | active |
| semicolons-end-items | Semicolons end items | `a := 1; b := a + 1; b` on one line | `2`: `;` ends an item | active |

### [Unicode names and operators](syntax.md#unicode-names-and-operators)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| column-in-other-normal-form | Column in another normal form | a file column `café` with U+0301, read as `café` with U+00E9 | the column is found | active |
| column-matches-twice | A name that matches two columns | file columns `a` with U+200B and `a` with U+2060, read as `a` | `ambiguous-name` that lists both | active |
| column-with-hidden-character | Column with a hidden character | a file column `amount` that ends in U+200B, read as `amount` | the column is found | active |
| compatibility-letter-in-name | Ligature in a name | `ﬁn := 1`, with U+FB01 | `syntax-error` that gives the name `fin` | active |
| greek-beside-latin | Greek letters beside Latin ones | `a`, `α`, `v` and `ν` in one program | `10`: four different names | active |
| lookalike-names | Names that look the same | `a` in Latin and `а` in Cyrillic | `ambiguous-name` with both characters | active |
| names-in-normal-form | One name in two normal forms | `café` declared with U+00E9 and read with U+0301, and `µ` read as `μ` | `3`: each pair is one name | active |
| names-python-folds | Names that Python folds together | `xᵢ := 1` and `xi := 2` | `-1`: they stay two variables on every target | active |
| not-before-not-in | not before a comparison with not in | `[not 1 not in [1, 2], ¬ 3 ∉ [1, 2]]` | `[TRUE, FALSE]`: `not` applies to the whole comparison | active |
| superscript-in-name | Superscript in a name | `x² + 1` | `syntax-error` that says to write `x^2` | active |
| type-in-uncased-script | A type in a script without case | `` type T値 = \| A \| B `` | `T値` is a type | active |
| unicode-comparisons | Unicode comparison operators | `≤`, `≥`, `≠`, `≈`, `∈` and `∉` | the results of `<=`, `>=`, `!=`, `~=`, `in` and `not in` | active |
| unicode-function-type | Unicode arrow in a function type | `twice(f: Int → Int, x: Int) := f(f(x))` | the type `Int -> Int` | active |
| unicode-logic-and-times | Unicode logic and multiplication | `¬ TRUE ∨ 2 × 3 == 6 ∧ TRUE` | `TRUE`, with the precedence of `not`, `or`, `*` and `and` | active |
| unicode-names | Names in several scripts | `α := 1`, `x₁ := 2`, `値 := 3` and `Δx := 4`, added | `10`: each name works on every target | active |

### [Literals](syntax.md#literals)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| backslash-in-path | Backslash in a path | `read_csv(p"conformance\data\sales.csv")` | `syntax-error` with a mechanical fix rewriting the path to `p"conformance/data/sales.csv"` | pending |
| date-interpolated-with-picture | Date interpolated with a picture | `"{day::DD/MM/YYYY}"` for years 2026 and 1 | `"04/07/2026"` and `"03/02/0001"`: a date picture pads the year to four digits | active |
| digit-separators-and-rest-patterns | Digit separators and rest patterns | `1_00_000`, `1.234_56 == 1.23456`, `1e1_0`; `not x > 0`; `[...rest]` | valid literals, Boolean negation of comparison, valid rest-only pattern | active |
| escaped-braces | Escaped braces | `"a\{b\}"` | the string `a{b}`, with no interpolation | active |
| hidden-character-escaped | Escaped hidden characters are shown escaped | `"a\u{202e}b\u{ad}\u{e0041}"` | the text prints with the same escapes on every target | active |
| joiners-in-text | Joiners in text | a string with U+200D between two emoji | accepted, and printed as written | active |
| path-interpolation-constant | Path interpolation computed statically | `name := "sales"; read_csv(p"conformance/data/{name}.csv")` | the sales table: the interpolated piece is known statically, so the input is resolved and locked | active |
| path-literal | Path literal | `read_csv(p"conformance/data/sales.csv")` | the same table as `read_csv("conformance/data/sales.csv")`; the literal has type `Path` | active |
| regex-literal-checked-statically | Regex literal validated statically | `select(matches(r"[z-a]"))` | `syntax-error`: the class range runs backwards | active |
| slot-echo-comparison | Comparison at the end of an echoed slot | `"{a == b=}"` and `"{a=}"` | a last `=` echoes the expression; `==`, `<=` and `>=` belong to it | active |
| slot-nested-string | String inside a string slot | `"{str_length("x")}"` and a string slot inside a string slot | a slot holds any expression, including another string | active |
| slot-unclosed | Unclosed string slot | `"{a"` | `bad-interpolation` at the opening brace | active |
| slot-unfinished-expression | Unfinished expression in a string slot | `"{a <=}"` | `bad-interpolation` inside the slot, never an unfinished program | active |
| text-names-runtime-helper | Text that names a runtime helper | `"call rp_int_sum"` | the text; the generated script defines no helper it does not call | active |
| time-literal-checked-statically | Time literal validated statically | `t"24:00"`, `t"9:30"` | `syntax-error`: a time is `hh:mm` or `hh:mm:ss` from `00:00` to `23:59:59` | active |
| time-literal | Time literal | `t"09:30"` | a value of type `Time` | active |
| unicode-escape | Unicode escape | `"caf\u{e9}"` | the string `café` | active |
| unknown-string-escape | Unknown string escape | `"C:\data"` | `syntax-error` naming the escape problem | active |
| unsupported-escapes | Escapes outside the set | `"a\bc"`, `"\x41"`, `"\065"` | `syntax-error`: only `\\ \" \' \n \t \r \{ \} \u{hex}` are escapes | active |

### [Grammar](syntax.md#grammar)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| assert-fails-on-row | An assert that one row breaks | an `assert` in a function used in `mutate`, with one bad row | `assertion-failed` | active |
| assert-in-definition | An assert that holds | `root(x) := { assert(x >= 0.0, "…"); sqrt(x) }` | the condition gives `sqrt` its domain | active |
| assert-name-elsewhere | A variable named assert | `assert := 3` | `assert` is an ordinary name outside a block | active |
| assert-on-column | An assert on a column | an `assert` in a function used in `mutate` | each row is checked | active |
| assert-stops-with-message | An assert that fails | an `assert` whose condition is `FALSE` | `assertion-failed`, with the message | active |
| constructor-quoted | Constructors with quoted names | `` type Smoker = \| `Never smoked` \| `Smokes daily` `` in expressions and patterns | the names order, print and match like any other constructor | active |
| formulas-rejected | Formulas are rejected | `f := y ~ x` | `unsupported-feature`, not silent acceptance | active |
| not-in | Not in | `x not in ys` and `not (x in ys)` over optional `x`, empty `ys` and `ys` containing `None` | identical results | active |
| pipe-into-holes | Pipe into holes | `sub(a, b) := a - b`; `g := 10 \|> sub(_, _)`; `g(3)` | `7`: the piped value fills the first hole and the call is a function of the rest | active |
| placeholder-partial-application | Placeholder partial application | `map([1.234, 5.678], round(_, 2))` | `[1.23, 5.68]` | active |
| trailing-commas | Trailing commas | trailing commas in parameters, arguments, tuples, lists, records and patterns | `(3, [1, 2], 3)` | active |
| unknown-module-import | Unknown module import | `import dplyr` | `unknown-module`, not silent acceptance | active |

### [Precedence](syntax.md#precedence)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| chained-comparisons | Chained comparisons | `0 < x <= 10` over `[0, 5, 10, 11]`; `1 < 2 > 0`; `1 == 1 == 1` | `[FALSE, TRUE, TRUE, FALSE]`; both others `syntax-error` | active |

### [Ranges and indexing](syntax.md#ranges-and-indexing)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| empty-and-reversed-ranges | Empty and reversed ranges | `1..0`; `1..5 \|> rev()`; `1:3` outside a selector | empty vector; `[5, 4, 3, 2, 1]`; `r-range` with fix `1..3` | active |
| group-policy-given-twice | A group policy given twice | `s \|> count(g, group_missing = skip, group_missing = keep)` | `wrong-arguments` | active |
| group-policy-needs-a-pack | A group policy for a function without a pack | `f(t) := t \|> summarize(n := n(), by = g)`; `s \|> f(group_missing = skip)` | `unknown-option` | active |
| missing-policy-given-twice | A missing policy given twice | `s \|> count(g, missing = skip, missing = keep)` | `wrong-arguments` | active |
| named-pack-needs-names | A pack of named columns without a name | `relabel(t, ...names: {...new}) := t \|> select(...names)`; `t \|> relabel(id := b, a)` | `wrong-arguments`, which shows `new_name := a` | active |
| pack-of-columns | A pack of columns | `tally(t, ...keys) := t \|> count(...keys)`; `region := 1`; `s \|> tally(region, product)` | each argument after the table is a column, passed on by `...keys`; a value named like a column is not read | active |
| pack-of-named-columns | A pack of named columns | `relabel(t, ...names: {...new}) := t \|> select(...names)`; `t \|> relabel(id := b, total := a)` | the columns `id` and `total` | active |
| pack-outside-table-function | A pack outside a table function | `f := fn(...xs) 1` | `unsupported-feature` | active |
| pack-takes-both-columns | A pack without a type takes both kinds of column | `pick(t, ...columns) := t \|> select(...columns)`; `t \|> pick(id := b, a)` | the columns `id` and `a` | active |
| pack-takes-call-policy | A pack takes the policy of its call | `tally(t, ...keys) := t \|> summarize(rows := n(), by = keys)`; `s \|> tally(g, group_missing = skip)` | the row whose key is missing is left out | active |
| range-spellings | Range spellings | `1..3`, `1<..3`, `1..<3`, `1<..<3` and the marked spellings `1=..=3`, `1=..3` | `[1, 2, 3]`, `[2, 3]`, `[1, 2]`, `[2]`; marked spellings are the same ranges | active |
| three-dots-for-the-rest | Three dots for the rest | `label(r: {name: String, ...rest}) := r.name`; `match r { {name, ...} => name }` | a row type and a record pattern take the rest with `...` | active |

### [Patterns](syntax.md#patterns)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| match-several-subjects | Match on several subjects | `match x, y { 0, _ => A, _, 0 => B, _, _ => C }` | exhaustive; selects per row | active |
| optional-match | Optional match | `match? score { 90.. => "A", ..<90 => "B" }` over `[95, None, 10]` | `["A", None, "B"]`, type `String?` | active |
| range-match-produces-enum | Range match produces an enum | `match bmi { ..<18.5 => Under, 18.5..<25.0 => Healthy, 25.0.. => Over }` on a column | enum column; exhaustive without `_` | active |
| record-pattern-in-binding | Record pattern in a binding | `{name, ...} := {name = "Ada", age = 36}` | `"Ada"`: a binding takes any irrefutable pattern | pending |

### [Settings](syntax.md#settings)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| helper-keeps-body-setting | Helper keeps its body's setting | `totals(d) := { set missing = skip; d \|> summarize(t := sum(x)) }` called on x `[1, None, 3]` | the helper keeps its body's policy wherever it is called: t is 4 | active |
| innermost-policy-wins | Innermost policy wins | `summarize(m := { set missing = skip; mean(x) }, missing = error)` with x `[1, None, 3]` | the innermost lexical policy wins: the block's skip, not the verb's error, so m is 2.0 | active |
| setting-ends-with-block | Setting ends with its block | `sum(xs)` after a block that ends with `set missing = skip` in it, xs `[1, None, 3]` | the block's setting expired at its closing brace: `missing-policy-required` | active |
| setting-inside-block | Setting inside a block | `{ set missing = skip; sum(xs) }` with xs `[1, None, 3]` | the block's setting is the lexical default inside the block: 4 | active |

## Types

### [Inference](types.md#inference)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| helper-instantiated-at-two-types | Helper instantiated at two types | `inc(x) := x + 1; (inc(2), inc(2.5))` | `(3, 3.5) : (Int, Float)` | active |
| library-function-keeps-type | A library function kept under a name | `size := abs`, then `map` of `size` over Floats and over Ints | `size` keeps the type of `abs`, so both calls are accepted | active |
| scalar-helper-on-scalar | Scalar helper on a scalar | `square(x) := x * x; square(3)` | `9 : Int` | active |

### [Inference core](types.md#inference-core)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| column-helper-type | Type of a column helper | `center(x) := x - mean(x)` shown by `:type` | signature shows the column-shaped parameter and result | active |
| date-and-period-helper | Date and period instances of one helper | `back(d) := d - months(1)` called with a `Date` and with a `Period` | the `Date` call clamps to the end of the month and the `Period` call subtracts months, on the reference and every dialect | active |
| extracted-helper-presence | Extracted helper result presence | `filter(0.0 != extracted(a), missing = error)` where `extracted(a) := a * 0.0` and `a: Int?` | `a` is present after the filter, as when the call is inlined: a helper's result is missing only where a parameter its body requires is missing | active |
| extracted-helper-promotion | Extracted helper argument promotion | `extracted(a, b) := a * b` called with `a: Int?` and `b: Float` | accepted: the `Int` argument promotes to `Float` as a numeric function argument, as `a * b` does inline | active |
| extracted-helper-with-date | Extracted helper with a date parameter | `extracted(m2) := m2 + days(-315)` called with a `Date` | accepted: a parameter added to a `Duration` is `Date` or `Duration`, settled at each call, so the call is typed as the inlined `m2 + days(-315)` | active |
| extraction-keeps-int-arithmetic | Extraction keeps Int arithmetic | `extracted(d, c, b) := d * c * b` called with two Int arguments whose product is outside the Int range and a Float | arithmetic-overflow, as when the product is written inline | active |
| helper-chain-adds-its-argument | A helper that adds its argument to another helper's result | `h0(x) := x + 1.0; h1(x) := h0(x) + x`, called on one Float and passed to `map` | as when the body of `h0` is written inside `h1` | active |
| helper-chain-checks-int | A helper chain checks Int arithmetic | `map([1, 9007199254740991], k1)` where `k1(x) := k0(x) - x` and `k0(x) := x + 1` | arithmetic-overflow on every target, because `k0` leaves the range | active |
| helper-chain-of-three | A helper that calls two helpers, one of which calls the other | `h2(x) := h1(x) * h0(x)`, where `h1(x) := h0(x) + x` and `h0(x) := x + 1.0` | as when the bodies are written inside `h2`, for one value and for a column | active |
| helper-chain-over-int | A helper chain called on an Int | `h1(x) := h0(x) + x` on the Int `3`, where `h0(x) := x + 1.0`, and `k1(x) := k0(x) - x` on `3` and `0.5`, where `k0(x) := x + 1` | an Int argument is converted once `h0` makes a Float; `k1` gives an Int for an Int and a Float for a Float | active |
| helper-chain-over-optional | A helper chain called on an optional value | `h1(x) := h0(x) + x`, where `h0(x) := x + 1.0`, on `1.5` and `None` | `None` stays `None` | active |
| helper-over-captured-int | Helper over a captured Int | `m := 3`, `f(x) := x * m`, then `f(2.5)` | `f : (Number) -> Number`; `7.5 : Float` | active |
| helper-over-reduction-checks-int | A helper called on a reduction checks Int arithmetic | `up(a) := a + 1` called on the largest x of a group, which is the largest Int | arithmetic-overflow on every target | active |
| helper-over-reductions | A helper called on reductions | `span(a, b) := b - a + 1` called on the smallest and largest x of each group | the same values as when the arithmetic is written inline | active |
| helper-value-checks-int | A helper passed as a value checks Int arithmetic | `map(xs, square)` where `square(x) := x * x` and a square is outside the Int range | arithmetic-overflow on every target | active |
| number-parameter | Number parameter | `f(x: Number) := x * 3`, then `f(2)` and `f(2.5)` | accepted; `6 : Int` and `7.5 : Float` | active |
| shared-helper-checks-int | A shared helper checks Int arithmetic | `square(x) := x * x` called on one Int whose square is outside the Int range | arithmetic-overflow on every target, as when the product is written inline | active |

### [Contextual requirements](types.md#contextual-requirements)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| contextual-higher-order-helper | Contextual helper through a higher-order helper | `center(x) := x - mean(x); apply(f, x) := f(x)` then `mutate(z := apply(center, value), by = group)` | same result as `mutate(z := value - mean(value), by = group)` | active |
| helper-drops-column-read | Helper drops a column its argument reads | helper selects `region` and `revenue`, then averages the substituted `revenue - cost` | `unknown-name` for `cost` | active |
| helper-filters-then-reduces | Helper filters then reduces an expression | `mean_active(data, x)` filters active then reduces x; call with `revenue - cost`, rows as `(active, revenue, cost)` = `(TRUE,100,60),(FALSE,200,20),(TRUE,300,250)` | `45.0`, not `90.0` or a length error | active |
| helper-inherits-missing-policy | Helper inherits the missing policy | `avg(x) := mean(x)` then `summarize(m := avg(x), missing = skip)` for `[1,None,3]` | `2.0`; helper inherits policy | active |
| helper-names-reduction | A helper that names a reduction, inside a verb | `center(x) := { middle := mean(x); x - middle }` in `mutate(..., by = group)` | the same values as `x - mean(x)`: a name inside the helper is evaluated per group | active |
| helper-replaces-its-column | Helper replaces a column it reads | helper replaces `revenue` with `revenue * 2`, then averages the substituted `revenue - cost`, from `(100, 60)` | `140.0`: the expression reads the replaced column | active |
| helper-through-higher-order-helper | Helper passed through a higher-order helper | pass contextual `mean_by` through a higher-order forwarding helper | deferred expression, group scope and policy requirements preserved; a parameter used both as a single value and reduced rejected with `shape-conflict` | active |
| lexical-policy-against-verb-policy | Lexical policy against a verb policy | `set missing = skip; avg(x) := mean(x)` called in a verb with `missing = keep`, x `[1,None,3]` | lexical skip yields 2.0; helper with no lexical policy inherits propagate and yields None | active |
| nested-reduction-group-scope | Nested reduction stays in group scope | `center2(x) := x - mean(x); f(x) := mean(center2(x))` with x `[2.0,4.0]` | scalar `0.0`; nested reduction stays in group scope | active |

### [Value types](types.md#value-types)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| compared-calls | A compared value is computed once | a helper that returns a tuple, compared with another call of it | both sides are full tuples and compare part by part | active |
| print-durations | Durations inside a tuple | days and months inside a tuple | each prints as the call that makes it | active |
| print-empty-vectors | Empty vectors inside a tuple | an empty `[Int]` beside a number and inside a record | an empty vector prints as `[]` | active |
| print-nested-records | Nested records and tuples | a record whose fields are a tuple, a record and a vector | fields print in order, each with its own type | active |
| print-optional-parts | Optional values inside tuples and records | present and missing numbers, text and tuples inside a tuple | a present value prints as itself and a missing one as `None` | active |
| print-quoted-text | Quoting inside a vector of tuples | a vector of tuples that hold quotes, backslashes, commas and a new line | text is quoted and escaped, so the parts stay clear | active |
| print-tuple-of-kinds | A tuple of every printed kind | a tuple of computed numbers, text, a Bool, a date, a time and a pattern | each part prints as it does alone | active |
| regex-value | Regex value | `p := r"^[A-Z]{3}\d+$"` | `p : Regex`, usable wherever a pattern is | active |
| tuple-and-record-equality | Equality of tuples and records | `==` and `!=` on tuples, nested tuples, records and tuples that hold vectors | every part must match; the order of record fields does not matter | active |

### [Constraints](types.md#constraints)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| bool-order | Bool has an order | `<`, `max`, `min` and `sort` on Bool | `FALSE` comes before `TRUE`, and the result stays a Bool | active |
| comparison-helper-mixed-types | Mixed types in a comparison helper | `earlier(a, b) := a < b`; `earlier("a", 1)` | `type-mismatch`: both sides share one comparable type | active |
| comparison-in-helper | Comparison in a helper | `earlier(a, b) := a < b` used on numbers, strings and dates | accepted: a comparison needs a comparable type, not a number | active |
| sort-needs-an-order | A helper that sorts needs an order | `s(xs) := sort(xs)` called with `PatientId` values | type error: `PatientId` has no `deriving (comparable)` | active |

### [Shapes and lifting](types.md#shapes-and-lifting)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| branching-helper-over-vector | A helper that branches, over a vector | `size(x) := if (x < 0) -x else x; size([1, -2])` | `[1, 2]`: the body uses only scalar operations, so the function lifts element by element | active |
| choice-lengths-differ | Choosing between vectors of different lengths | `if ([TRUE, FALSE]) rev([1]) else 0` | type error: both lengths are known | active |
| coalesce-lengths-differ | Filling a vector from one of another length | `coalesce([None, 2, None], rev([5]))` | type error: both lengths are known | active |
| condition-over-vector | A condition over a vector | `x := [1.0, 5.0]; if (x > 2.0) x else 0.0` | `[0.0, 5.0]`: the condition chooses at each element and evaluates only the chosen branch there | active |
| constant-lengths-differ | Constant vectors of different lengths | `v + rev(w)` where `v` has three items and `w` two | type error: both lengths are known | active |
| converting-helper-as-value | A scalar helper that converts its argument, as a value | `half(x) := x / 2; map([1, 2], half)` | `[0.5, 1.0]`: only a helper that reduces its argument cannot be passed as a value | active |
| fallback-over-vector | A fallback over a vector | `coalesce([1, None], 0)` | `[1, 0]`, with no missing item left: `coalesce` and `??` lift over a vector | active |
| group-match-with-column-arms | Group match with column arms | `match sum(x) { 0.0 => 0.0, total => x / total }` for each `g` in `mutate` | one arm for each group, whose column keeps a value for each row | active |
| guard-leaves-reduction-unrefined | A guard does not refine a reduction's input | `d \|> mutate(a := if (some(value)) mean(value) else 0.0)` over a column that can be missing | `missing-policy-required`: `mean` also reads the rows where the guard is false | active |
| keep-where-other-present | One vector kept where another is present | `match? y { _ => x }` centred and squared, with and without missing items | only complete pairs are read; no policy is needed when nothing is missing | active |
| library-function-as-value | A scalar library function as a value | `map([1, 0, -1], positive)` | `[1, None, None]` | active |
| lifting-over-vectors | Lifting over vectors | `square([1, 2, 3])` and `[1, 2] + [3, 4]` | `([1, 4, 9], [4, 6])`: functions and operators lift over vectors | active |
| match-lengths-differ | Matching vectors of different lengths | `match [1, 2], [1] { a, b => a + b }` | type error: both lengths are known | active |
| match-on-group-value | Match on a group's value | `match sum(x) { 0.0 => 0.0, total => max(x) / total }` for each `g` in `summarize` | one arm for each group, as `if` chooses: `[0.6666666666666666, 0.0, 1.0]` | active |
| match-optional-vector | Match over a vector with missing items | `match` with a `None` arm and `match?`, over `[1, None]` | the `None` arm answers for the missing item; `match?` leaves it missing | active |
| match-over-vector | Match over a vector | a `match` on ranges, applied to a number and to a vector | chooses at each element | active |
| match-several-vectors | Match over several vectors | `match x, y` where one subject is a vector and the other a vector or a number | the subjects lift together | active |
| other-table-reads-column | Column captured by another table's stage | inside `mutate`, a block names a column and then uses that name in a `filter` of another table | rejected with `row-domain-mismatch`: the name reads the rows of the outer stage, which the inner stage does not have | active |
| other-table-reads-reduction | Reduction captured by another table's stage | inside `mutate`, a block names `mean(x)` and then uses that name in a `filter` of another table | rejected with `row-domain-mismatch`: the reduction would read the inner table's rows instead of the outer ones | active |
| other-table-reads-value | Single value captured by another table's stage | inside `mutate`, a block names a single value and uses it both in a `filter` of another table and beside a column | accepted: a single value has no rows of its own | active |
| product-over-group-range | Product over a group's range | `summarize(orders := prod(1..n()))` over 3 rows | 6: a range whose bound is the group's own count | active |
| ranges-bounded-by-group-count | Ranges bounded by a group's count | `sum(1..n())`, `mean(2..n())` and `sum(1..3)` for groups of 2 and 1 rows | each group's own range is reduced; `mean(2..1)` is `None`, for an empty range | active |
| reduction-in-vector-arm | Reduction in an arm over a vector | a `match` arm with a guard that subtracts the mean of its subject | the mean reads the whole vector | active |
| scalar-helper-over-column | Scalar helper lifted over a column | `mutate(s := square(revenue))` | element-wise; `s : Float` | active |
| single-item-vector-stays | A vector of one item does not broadcast | `rev([1]) + [1, 2]` | type error: both lengths are known | active |
| vector-attached-by-position | Vector attached by position | mutate using an independently materialised vector of the same length | rejected with `row-domain-mismatch`: equal length does not align a vector with the rows | active |
| vectors-different-lengths | Vectors of different lengths | `[1, 2, 3] + [1, 2]` | type error: the vectors have 3 and 2 items | active |

### [Optional values](types.md#optional-values)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| and-with-missing-left | The right side of `and` where the left is missing | `between(x: Int?) := x > 0 and x < 9`, applied to `None` and `3`, and `v > 0 or v < -2` over `[None, 6]` | `(None, TRUE)` and `[None, TRUE]`: a comparison that is missing does not prove its input present | active |
| annotated-optional-vector | Annotated optional vector | `xs: [Int]? := None` and `ys: [Int]? := [1, 2]`, then `xs` | both accepted; `xs : [Int]?`, a vector or None | active |
| double-negation-in-filter | A double negation in a filter | `filter(not (not (id > 3)))` | the rows where `id > 3`; generated R must not print `!!`, which unquotes | active |
| kleene-logic | Kleene logic | `FALSE and None`, `TRUE or None`, `TRUE and None`, `FALSE or None`, `not None` with Bool? operands | FALSE, TRUE, None, None, None | active |
| lifting-keeps-column-optional | Lifting keeps a column optional | `mutate(s := square(cost))`, `cost : Float?` | `s : Float?` | active |
| match-on-helper-parameter | `match?` on a helper's parameter | `size(x) := match? x { v => if (v < 0) -v else v }` over a column that can be missing | `None` where the input is missing; over a required column the result stays required | active |
| optional-vectors-and-items | Optional vectors and optional items | `Some([1, 2, 3])` and `[1, None]` | `([Int]?, [Int?])`: a whole vector or None, and a vector whose items may be None | active |
| presence-predicates | Presence predicates | `x == None`, `x != None`; `some(x)`, `none(x)` on `[1, None]` | comparisons rejected; predicates `[TRUE,FALSE]`, `[FALSE,TRUE]` | active |
| presence-test-refines-branch | Presence test refines its branch | `if (some(x)) x + 1 else 0`, x is Int? | present Int; missing element becomes 0 | active |
| present-argument-optional-parameter | Present argument to an optional parameter | `f(x: Float?) := x ?? 0.0` called with `1.0`, `Some(2.0)` and `None` | `(1.0, 2.0, 0.0)`: a present argument meets an optional parameter | active |

### [Numbers](types.md#numbers)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| approximate-comparison-symmetric | Approximate comparison is symmetric | `1.0 ~= 1.000000001` in both operand orders; `0.0 == -0.0` | TRUE in both approximate comparisons; exact TRUE for zero | active |
| exact-and-approximate-equality | Exact and approximate equality | `x == 0.3`, `x : Float`; `x ~= 0.3` | exact and approximate comparisons respectively; neither changes with binding extraction | active |
| float-overflow | Float overflow | `1e308 * 1e308` | arithmetic-overflow; never infinity or `None` | active |
| guarded-rows-overflow | Overflow at rows a guard excludes | `filter(c < 2 and c * 9007199254740991 > 5)` and `if (b < 10) b + 5 else 0`, where the arithmetic overflows only in rows the guards exclude | the rows and values, with no error | active |
| int-overflow-and-literals | Int overflow and out-of-range literals | maximum Int plus one; literal `9_007_199_254_740_992` | overflow; out-of-range literal error | active |
| int-sum-overflow-any-order | Integer sum overflow in any order | integer sum `[MAX,1,-MAX]` and permutations | arithmetic-overflow in every order: the sum of magnitudes leaves the Int range | active |
| integer-division-truncates | Integer division truncates | `[div(7, 2), div(-7, 2)]` | `[3, -3]` | pending |
| largest-int-as-float | Largest exact Int promotes to Float | `i := 9_007_199_254_740_991; i * 1.0 - 9_007_199_254_740_990.0` | `1.0 : Float`; every Int promotes to Float exactly | active |
| mixed-int-and-float-promote | Mixed Int and Float promote | `100 * 0.75`; `[1, 2.5]`; `if (TRUE) 1 else 2.5` | `75.0`; `[1.0, 2.5]`; `1.0`, all float elements/results | active |
| negative-zero-from-int | Negative zero from Int arithmetic | `Float(v * -1)` where `v` is the Int `0` | `[0.0]` on every target: an Int has no negative zero | only python-polars |
| overflow-before-missing-value-check | An overflow before a missing-value check | `mutate(w := Int(round(reading)) * 9007199254740991)`, then `mean(w)` with `missing = error`, where one row overflows and another is missing | arithmetic-overflow, from the earlier step | active |
| overflow-behind-bool-result | Overflow behind a Bool or Int result | `filter(x * x > 1.0)` in a session, where a row holds `1e300` | `arithmetic-overflow`, as `mutate(y := x * x)` gives | active |
| overflow-behind-comparison | Overflow behind a comparison in a new column | `mutate(big := x * x > 1.0)`, where a row holds `1e300` | `arithmetic-overflow`: the comparison hides no infinite value | active |
| product-over-vector | A product over a vector | `prod([2, 3, -4])` | `-24.0`, a `Float` even for `Int` input | active |
| product-overflow | A product too large for a Float | `prod([1e200, 1e200])` | `arithmetic-overflow`: a nonfinite result fails | active |
| sign-is-an-int | The sign of a number is an Int | `[sign(1.5), 0.5]`, also with `sign` kept under a name | the vector holds Floats, as `[1, 0.5]` does | active |
| structural-equality | Equality compares vectors, tuples, records and variants by value | `==` and `!=` over equal and unequal vectors, tuples, records with reordered fields, and variants; a tuple searched for with `in` | one Bool per comparison; record fields compare by name | active |
| unselected-group-overflow | Overflow in a group no row asks for | a grouped `if (b < 10) sum(b) else 0`, where the sum overflows only in the group whose rows all take the other branch | the values, with no error; without `by`, some row asks for the sum and it is `arithmetic-overflow` | active |

### [Refinement-aware exhaustiveness](types.md#refinement-aware-exhaustiveness)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| bare-pattern-present-value | Bare patterns cover a present value | `match` on a `Bool?` with arms `TRUE`, `FALSE` and `None`, and on an `Int?` with ranges and `None` | exhaustive: a literal or range covers the present value | active |
| bound-makes-match-exhaustive | Bound makes a range match exhaustive | `filter(x >= 0) \|> mutate(b := match x { 0..<2 => 1, 2.. => 2 })` | the known bound makes the range match exhaustive | active |
| bounded-column-range-match | Range match over a bounded column | `elevation` (four ranges over `[1, 3000]`) applied to a contract-bounded column, then to an unbounded one | first checks; second is `nonexhaustive-match` naming the uncovered intervals | pending |
| earlier-arm-bounds-later-one | Earlier arm bounds a later one | `match v { ..<1.0 => 0.0, _ => log(v) }` called with `-3.0` | the arm after an unguarded half-line arm knows `v >= 1`, so `log` needs no proof: `0.0` | active |
| gap-between-range-patterns | Gap between range patterns | `match x { ..<3500 => "small", 3600.. => "large" }` | `nonexhaustive-match` naming the uncovered interval `3500..<3600` | pending |
| overlapping-range-patterns | Overlapping range patterns | `match x { ..3500 => "small", 3500.. => "large" }` | `overlapping-patterns` naming `3500` | pending |
| unbounded-range-match | Unbounded range match | `mutate(b := match x { 0..<2 => 1, 2.. => 2 })` with no bound on `x` | negative values are uncovered: `nonexhaustive-match` | active |

### [Sign, interval and presence refinements](types.md#sign-interval-and-presence-refinements)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| abs-bounds-follow-the-definition | Bounds of abs follow its definition | `filter(x >= -3 and x <= 2, x % 2 == 1)`, then `match abs(x) { 0..3 => ... }` and `9 / abs(x)` | the match covers every value; the divisor is not zero | active |
| abs-of-negative-range | abs of a range below zero | `filter(x < -1)`, then `match abs(x) { 1<.. => ... }` for a Float | the match covers every value: `abs(x)` is above 1, and the branch for `x >= 0` cannot run | active |
| abs-of-nonzero-is-positive | abs of a value that is not zero | `filter(x != 0)`, then `match abs(x) { 0<.. => ... }` for a Float | the match covers every value: `abs(x)` is above 0 | active |
| bound-variable-carries-requirement | Bound variable carries a requirement | `match v { n => log(n) }` called with `-1.0` | the bound variable carries the subject's requirement to the call: `refinement-required` | active |
| bounds-through-arithmetic | Bounds through arithmetic | `filter(x >= 1 and x <= 3) \|> mutate(r := 10 - x)` | bounds from the filter flow through arithmetic: `x in 1..3`, `r in 7..9` | active |
| call-inside-domain | Call inside the domain | `inverse(x) := 1.0 / x`; `inverse(4.0)` | a call inside the domain is accepted: `0.25` | active |
| comparison-with-named-zero | Comparison with a named zero | `zero := 0.0; x == zero` versus `x == 0.0`, including signed zero and tiny nonzero | identical exact results and refinements | active |
| divide-by-zero-row | A zero divisor in the data | `mutate(r := 1 / x)` where a row holds `x = 0` | `refinement-required`, which names the domain and the safe helpers, not an overflow | active |
| divide-by-zero-scalar | A column divided by a value that is zero | `n := sum([1, -1]) ?? 0`, then `mutate(r := x / n)` | `refinement-required`, as when the divisor is a column | active |
| division-by-unknown-sign | Division by a column of unknown sign | `mutate(rate := cases / population)` on unknown population; locked population containing zero or all nonzero | pending domain obligation; zero fails; all nonzero accepted on explicit lock; filter or ratio works without snapshot proof | pending |
| division-by-zero | Division by zero | `3.0 / 0.0` | `refinement-required`: the divisor is known to be 0 | active |
| domain-check-in-empty-summary | A summary of an empty table divides once | `summarize(r := 1 / n())` on an empty table | `refinement-required`: the summary has one row, whose divisor is 0 | active |
| domain-check-without-rows | No row reaches the operation | `mutate(q := x / size, r := x / n_distinct(x), total := sum(x / size))` on an empty table, where `size` is 0 | an empty table: nothing is divided, so no check fails | active |
| filter-learns-through-helper | A filter learns through a helper | `debt(b) := -b` and `above(a, b) := -1 + b > a`, then `filter(debt(c) < 0 and above(c, b))`, `sqrt(c)` and `sqrt(b - c)` | accepted: the filter proves `c` and `b - c` positive, as it does with both helpers written out | active |
| float-remainder-by-zero-row | A Float remainder by zero in the data | `mutate(r := 6.5 % x)` where a row holds `x = 0` | `refinement-required` | active |
| fractional-power-of-negative | Fractional power of a negative | `(-8.0) ^ 0.5` | `refinement-required`: a negative base with a fractional exponent | active |
| group-count-positive | Group count is positive | `summarize(s := sqrt(-n()), by = x)` | `n()` is at least 1 in a group, so the operand is negative: `refinement-required` | active |
| guard-protects-arm | Guard protects its arm | `match x { _ if x > 0.0 => log(x), _ => 0.0 }` called with `-1.0` and with an unguarded arm | the guard protects its arm: `0.0`; without it, `refinement-required` | active |
| guarded-domain-rows | A guard excludes the invalid rows | `if`, `and` and `filter` that keep `/`, `%`, `sqrt`, `log` and `^` away from the rows outside their domain | the values, with no error | active |
| guarded-log | Guarded log | `if (x > 0.0) log(x) else None` | type-checks; `log` receives only positive values | active |
| helper-negation-refines-column | A helper that negates its parameter refines the column | `filter(falls(x))` with `falls(x) := -x <= 0.0`, then `match x { 0.0.. => 1 }` | accepted: the filter bounds `x` as `filter(-x <= 0.0)` does, so the range covers it | active |
| helper-predicate-refines | Helper predicate refines | `big(v) := v >= 2`; `filter(big(x))` | the helper's proposition refines `x` exactly as `filter(x >= 2)` does | active |
| if-filter-reads-one-branch | An if with one branch that reads a column | `filter(if (y > 0) x > 1 else y < 9, missing = skip)`, then `filter(x > 3)` | `optional-condition`: the other branch does not prove `x` present | active |
| if-in-filter-proves-present | An if whose branches both read a column | `filter(if (y > 0) x > 1 else x < 9, missing = skip)`, then `filter(x > 3)` | `x` is present after the first filter, so the second needs no missing policy | active |
| interval-parameter | Interval parameter | `p(x: Float in 0..1) := x`; `p(0.5)`, `p(1.5)`, `p(mean(probs))` where `probs` has contract bounds [0, 1] | 0.5; `refinement-required` naming (1, 1.5]; checks | pending |
| interval-shown-as-written | Interval shown as written | `Float in 0<..<1` written as a parameter and displayed by `:type` | displayed as written | pending |
| log-of-nonpositive | Log of a nonpositive | `log(0.0)` | `refinement-required`: the operand is known not to be positive | active |
| log-of-zero-row | A log of zero in the data | `mutate(r := log(x))` where a row holds `x = 0` | `refinement-required` | active |
| nonzero-from-comparison | Nonzero from exact comparison | `x != 0` and `zero := 0.0; x != zero`, x is `1e-300` | both TRUE, nonzero refinement from exact comparison to known zero | active |
| own-mean-of-missing-group | A hand-written mean of a group with no present value | `sum(x) / sum(some(x))` by group, where every `x` of one group is missing | `None` for that group: the count is zero only where the sum is `None`, so nothing is divided | active |
| own-mean-of-missing-items | A hand-written mean of a vector with no present item | `sum(xs) / sum(some(xs))` over `[1.0, 2.0]` and over a vector whose items are all missing | `1.5` and `None`: the count is zero only where the sum is `None`, so nothing is divided | active |
| pending-obligation-over-data | Pending obligation over data | `mutate(q := 8.0 / x)` over data whose `x` is not proved nonzero | a pending obligation over the snapshot, not a type error; the values are computed | active |
| power-outside-domain-row | A fractional power of a negative in the data | `mutate(r := y ^ 0.5)` where a row holds `y = -4.0` | `refinement-required` | active |
| refined-alias | Refined alias | `type Probability = Float in 0..1`; `p(x: Probability) := x`; `p(1.5)` | `refinement-required` naming the alias's interval | active |
| refinement-comparison-shorthand | Comparison shorthand in a refinement | `type Negative = Float < 0`; `f(x: Negative) := x`; `f(1.0)` | `refinement-required`: `< 0` is `in ..<0` | active |
| relation-tightens-interval | Relation tightens an interval | `filter(x < y and y < 1000)` | relation and interval tighten each other: `x <= 998` | active |
| remainder-by-zero-row | A remainder by zero in the data | `mutate(r := 7 % x)` where a row holds `x = 0` | `refinement-required`: the result is never `None` or NaN | active |
| requirement-through-nested-helpers | Requirement through nested helpers | `inverse(x) := { d := x - 1.0; 1.0 / d }`; `twice(y) := inverse(y + 1.0)`; `twice(0.0)` | the helper's requirement reaches through the local binding and the outer helper to the call: `refinement-required` | active |
| residue-classes | Residue classes | `filter(x % 2 == 1) \|> mutate(q := 6 / x, next := x + 1, r := x % 2)` | odd `x` is nonzero, so the division needs no proof; `next` is even and `r` is 1 | active |
| root-of-negative-row | A negative root in the data | `filter(sqrt(y) > 0)` where a row holds `y = -4.0` | `refinement-required`, though the comparison would hide the invalid value | active |
| scalar-domain-values | Operands inside their domain pass the check | `3 / n`, `7 % n`, `sqrt(n)`, `log(n)`, `(-n) ^ n` and `n ^ 0.5` where `n` is 1 but not known to be | the values: a check changes no result | active |
| square-root-negative | Square root of a negative | `sqrt(-4.0)` | `refinement-required`: the operand is known to be negative | active |
| sum-bound | Sum bound | `filter(x + y <= 5 and y >= 2)` | a sum bound with a column bound gives `x <= 3` | active |
| underflow-is-not-nonzero | Underflow to zero is not nonzero | `x := 1e-200 * 1e-200; 1.0 / x` | x is zero; divisor refinement not established, type error | active |
| underflow-not-positive | Underflow is not positive | `exp(-1000.0)` | `0.0`, no positive refinement | active |
| vector-divide-by-zero | A zero divisor in a vector | `map([1, 0], fn(x) 1 / x)` | `refinement-required` in a session, for one element as for a column | active |
| vector-domain-missing | A missing operand breaks no requirement | `8 / xs`, `7 % xs`, `sqrt(xs)`, `log2(xs)`, `xs ^ 0.5` and `2 ^ xs` over `xs := [4, None]` | the missing item stays missing, with no error | active |
| zero-arm-protects-later-arm | A zero arm protects later arms | `match x { 0 => 0.0, n => 10 / n }` called with `0` and `4` | the second arm knows `n != 0`, as the `else` of `if (x == 0)` does: `[0.0, 2.5]` | active |
| zero-times-column | Zero times a column is zero | `1.0 / (0 * id)` over an Int column `id` | refinement-required: the divisor is exactly 0 | active |

### [Conversions](types.md#conversions)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| column-out-of-int-range | A column out of the Int range | `Int(round(reading * 1e20))` over a column | conversion-range error when the session evaluates it | active |
| conversion-out-of-range | Conversion out of the Int range | `Int(round(1e100))` | conversion-range error, not wrap or None | active |
| conversion-range-before-missing-condition | A conversion out of range before a missing condition | `filter(0 < Int(floor(c)), missing = error)` where one `c` is `1e300` and another is missing | `conversion-range`: the conversion fails before the condition is read | active |
| convert-missing-value | Converting a missing single value | `Int(round(parse_float_or_none("B")))`, and `Float` and `String` of `parse_int_or_none("B")` | `None` for each: a conversion keeps a missing value missing | active |
| explicit-conversions | Explicit conversions | `Int` of each rounding, of a Bool and of an Int; `Float` of an Int and a Bool; `String` of a number and a Bool | whole values become Int, a Bool becomes 0 or 1, and String gives the display format | active |
| float-to-int | Float to Int conversion | `Int(x)` with `x : Float` | type error: a Float is not known to be whole; `Int(round(x))` is accepted (statistic-from-other-statistics) | active |
| generated-names-never-capture | Generated code never captures a user's name | bindings named `subject`, `v`, `i`, `item`, `reduced_values` and `fallback_value` used inside `match`, `seq`, `in`, `sum` and `??`, and a path interpolated into a string | every expression sees the user's binding, and an interpolated path inserts its text unquoted | active |
| newtype-display | Printing and inserting a newtype | a `PatientId` printed alone, in a vector and in a tuple, and inserted in text | printing keeps the wrapper; interpolation and `String` use the base value | active |
| printing-rounds-floats | Printing rounds floats to 4 significant digits; interpolation keeps every digit | Print ordinary floats, the largest finite Float, and a variant containing a Float | `(0.3, "0.30000000000000004", 0.3333, 1.798e+308, Boxed(1.235))` | active |
| text-of-number-columns | Text of number columns | a Float column, its product with `1e-5`, and an Int column, each written as text in a `mutate` | the display format on every target | active |
| whole-columns-convert | Whole columns convert | a rounded column, its sum with a whole number, and a Bool, converted in a later `mutate` | the checker remembers that the column is whole; missing stays missing | active |

### [Records and rows](types.md#records-and-rows)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| annotated-table-parameter | Annotated table parameter | `names(c: Table<{customer_id: Int, name: String}>) := c \|> select(name)` called on a read | the annotated table parameter is the same table as an unannotated one: the result is the selected table on every target | active |
| columns-of-unrelated-tables | Columns of unrelated tables | columns of two unrelated tables combined in one `mutate` | type error | active |
| empty-table-alias | Empty table of a named row type | `type Visit = {id: Int, age: Int?}` and `visits: Table<Visit> := Table([])` | a table with the columns of `Visit` | active |
| empty-table-enum-column | Empty table with enum and newtype columns | `t: Table<{size: Size, seat: Seat}> := Table([])` | no rows, and both columns keep their types when rows are bound to it | active |
| empty-table-every-type | Empty table of every type | `t: Table<{i: Int, f: Float, s: String, b: Bool, d: Date, c: Time, o: Int?}> := Table([])` | no rows, and each column keeps its type through later verbs | active |
| empty-table-in-verbs | Verbs on an empty table | `t \|> summarize(total := sum(x), n := n(), by = g)` | no groups, so no rows | active |
| empty-table-without-type | Empty table without a row type | `Table([])` | `wrong-arguments`: nothing gives its columns | active |
| empty-table-wrong-type | Empty table annotated as a number | `t: Int := Table([])` | `type-mismatch` | active |
| generic-record-alias | Generic record alias | `type Keyed<K> = {customer_id: K, name: String}` used as `read_csv(..., schema = Keyed<String>)` | accepted: `customer_id` is read as `String` | active |
| non-record-alias-as-schema | Non-record alias as a schema | `type Id = Int` used as `read_csv(..., schema = Id)` | rejected: a schema is a record type, `wrong-arguments` | active |
| record-alias-as-schema | Record alias as a schema | `type Customer = {customer_id: Int, name: String}` used as `read_csv(..., schema = Customer)` and as the annotation `Table<Customer>` | accepted: the alias means the same as the record type it names | active |
| table-annotation-column-order | Table annotation and column order | helper annotated `(t: Table<{a: Int, b: String}>)` applied to a table whose columns are `b, a` | accepted; the result keeps the order `b, a` | active |
| table-from-records | Table from records | `Table([{a = 1}, {a = 2.5}])` | table `{a:Float}`; unordered, no inferred uniqueness solely from construction | active |

### [Variants and enums](types.md#variants-and-enums)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| as-enum-listed-levels | as_enum with a list of levels | `as_enum(island, levels = ["Biscoe", "new york"])` | `wrong-arguments`, showing the `type` line to write | active |
| as-enum-of-a-match | as_enum of a match | `as_enum(match code { "s" => "Small", _ => "Large" })` | `wrong-arguments`: `as_enum` needs a declared enum | active |
| constructor-shared-by-types | A constructor that two types declare | `A.Yes` and `B.Yes` in expressions and patterns, with `No` declared once | each names its own type; `No` needs no type | active |
| constructor-shared-needs-type | A shared constructor needs its type | `Yes` written bare when `A` and `B` both declare it | `ambiguous-name`, listing `A.Yes` and `B.Yes`; context never chooses | active |
| deriving-needs-enum | deriving on a variant with fields | `type Reading = \| Measured(value: Float) \| Offline deriving (comparable)` | `wrong-arguments`: only an enum or a newtype derives an order | active |
| enum-column-beside-single-values | Single enum values beside columns | an enum variable, an optional one and an `if` that reads no column, compared in `mutate` and in the `fill` of `complete` | the listed order; a missing value gives `None` | active |
| enum-column-compares | Enum column compares by declaration | `size < High`, `size == Mid` and `size in [Low, High]` on an optional enum column | declaration order; missing where the value is missing | active |
| enum-column-computed | Computed enum column | enums from `if` and `match`, ordered inside the same verb | the order is the declaration order even where no column holds the values yet | active |
| enum-column-from-blocks | Enums computed in blocks, matches and helpers | `match`, a block with a local name, and a helper that reads its argument twice, each compared with a level in `mutate` or `filter` | the comparison follows the listed order, and every local name keeps its value | active |
| enum-column-groups | Enum column in groups | `summarize` by an enum column, with the largest and smallest enum of each group | one row for each value that is present; `max` and `min` follow the declaration | active |
| enum-column-joins | Enum column as a join key | `left_join` on an enum column, with a missing key and a level that has no match | rows match by constructor; the joined enum column keeps its type | active |
| enum-column-missing | Missing values in an enum column | `size ?? Low`, `max` over gaps, and a `match` that handles `None` | the filled column holds the enum; `max` with `skip` ignores missing values | active |
| enum-column-pull | Pull an enum column | `pull(size)` on an enum column with a missing value, then `sort`, `max`, `==` and `match` on the vector | a vector of enum values that keeps the listed order; missing values stay `None` | active |
| enum-column-reshapes | Enum column in combined and reshaped tables | `bind_rows`, `pivot_longer` and `complete` over enum columns | the columns keep the enum and its order; an unused level can be supplied | active |
| enum-column-sample | Sample rows that hold an enum | `slice_sample(n = 9, seed = 1)` on three rows with an ordered enum column, then `arrange(size)` and `size > Low` | every row, in the listed order of the levels; the column is still an enum | active |
| enum-column-slices | The extreme rows of an ordered enum column | `slice_max` on an enum column by group, then `slice_min` on a computed enum, with `deriving (comparable)` | the listed order of the levels; tied rows are kept | active |
| enum-column-sorts | Enum column sorts by declaration | `arrange(size)` and `arrange(desc(size))` on an enum column | declaration order, not the order of the names; missing values last | active |
| enum-column-text | Enum column as text | an enum column interpolated in text and converted with `Int` | the constructor name; the stored value | active |
| enum-from-data-lone | Enums outside a table | `as_enum` on vectors and single values | the same levels and order as in a column | active |
| enum-from-data-numbers | Enum from integers and Bool | `as_enum(code, Code)` and `as_factor(b, Flag)` | the constructors that store the values, in the declared order; `Int` gives the value back | active |
| enum-from-data-ordered | A match gives an ordered enum | `match size {...}` with the constructors of an ordered enum, then `max`, `>=` and `slice_max` | the declared order | active |
| enum-from-data-same-levels | Tables that share an enum | `bind_rows` of two columns made by `as_enum` with one type | one type, so the tables bind | active |
| enum-from-data | Enum from data | `as_enum(island, Island)` over values Biscoe, Torgersen and `None` | levels in the declared order; `None` kept last in the sort; the absent level Dream is allowed | active |
| enum-level-match | Matching an enum from data | `match island { Biscoe => 1, Dream => 2, Torgersen => 3, None => 0 }` | exhaustive without `_` | active |
| enum-level-text-compares | Text beside an enum in a comparison | `size in ["High", "Low"]` on an enum | `type-mismatch` statically, naming the constructor to write | active |
| enum-level-text-declared | Text beside a declared enum | `filter(size == "High")` where `size` is a `Size` | `type-mismatch`: a declared enum keeps its constructors | active |
| enum-level-text-filter | Text beside an enum in a filter | `filter(island == "Biscoe")` with `island` made by `as_enum` | `type-mismatch` statically, saying to write `Biscoe` | active |
| enum-level-text-match | Text as a pattern on an enum | `match island { "Biscoe" => 1, _ => 2 }` | `type-mismatch` statically, saying to write `Biscoe` | active |
| enum-level-text-unknown | Text that is no level | `filter(size == "Hihg")` on an enum | `type-mismatch` statically, listing the constructors | active |
| enum-level-text-variable | A String variable beside an enum | `filter(size == wanted)` with `wanted := "High"` | `type-mismatch` | active |
| enum-merges-levels | Merging the levels of an enum | `match size { Small \| Medium => Regular, Large => Big }` from one enum to another | each row gets the merged level | active |
| enum-order-beside-quoted-names | An ordered enum beside quoted names | helpers named `` `match` ``, `sorted` and `index` beside `sort` and `max` on an ordered enum | the helpers do not replace the host functions that order the levels | active |
| enum-order-missing-and-helpers | An ordered enum with missing values and helpers | `sort`, `max`, `rank` and `<` on an ordered enum with `None`, with no values, in a helper that calls another, and in a helper passed to `reduce` or `map` | `None` sorts last and stays `None` in a comparison; the largest of no values is `None` | active |
| enum-order | An ordered enum | `<`, `max`, `min` and `sort` on `type Size = \| Low \| Mid \| High deriving (comparable)`, directly and through helpers | the listed order, not the order of the names; missing values sort last | active |
| enum-renames-levels | Renaming levels with a match | `match code { "s" \| "small" => Small, "m" => Medium, _ => Large }` | the constructors in their declared order; arms with one result share a level | active |
| enum-renames-ranges-uncovered | A number that no range covers | `match age { 0..17 => Child, 18.. => Adult }` on an Int column | `nonexhaustive-match` statically | active |
| enum-renames-ranges | Levels from ranges | `match age { 0..17 => Child, _ => Adult, None => None }` on an optional column | levels in declared order; `None` stays `None` | active |
| enum-renames-uncovered | A renaming match without a catch-all | `match code { "s" => Small, "l" => Large }` on text | `nonexhaustive-match` statically | active |
| enum-reorder-compares | Comparing in the new order | `size < Low`, `max(size)` and `slice_max` after a reorder to High, Mid, Low | High < Mid < Low | active |
| enum-reorder-equality-helper | Equality in a helper across two orders | `same(a, b) := a == b` called with two orders | orders do not matter to equality | active |
| enum-reorder-equality-then-choice | A helper that compares and combines one order | `first(x, y) := if (x == y) x else y` called with records in one order | the helper is accepted, and its result keeps the order | active |
| enum-reorder-equality-then-tie | A helper that compares and combines | `first(x, y) := if (x == y) x else y` called with records in two orders | `type-mismatch`: `==` accepts two orders and `if` does not | active |
| enum-reorder-equality | Equality across two orders | `size == other`, `in` and `match` where `other` is reordered | orders do not matter to equality | active |
| enum-reorder-helper-any-order | A helper takes any order | `small(x: Size) := x < Mid` on a declared and a reordered column | each call compares in the order of its argument | active |
| enum-reorder-join-two-keys | Joining on two keys, one a reordered enum | `left_join(prices, by = [shop, size == cup])`, where `cup` lists the levels in another order | the rows match on both keys, and `size` keeps the order of the left table | active |
| enum-reorder-join | Joining a reordered enum | `left_join` of a `Size` key with its reordered enum | the rows match, and the left table keeps its order | active |
| enum-reorder-list-equality-helper | Equality of records in a helper across two orders | `same({x = a}, {x = b})` and `same({x = [a]}, {x = [b]})`, where `same(x, y) := x == y` and `a` and `b` have different orders | orders do not matter to equality | active |
| enum-reorder-list-equality | Equality of lists and records across two orders | `==` and `!=` on lists, records and records of lists, where `a` and `b` have different orders | orders do not matter to equality at any depth | active |
| enum-reorder-missing-level | Reordering without a level | `enum_reorder(size, levels = [High, Low])` | `nonexhaustive-match`, naming Mid | active |
| enum-reorder-not-an-enum | Reordering text | `enum_reorder` on a String | `type-mismatch` | active |
| enum-reorder-repeated-level | Reordering with a repeated level | `enum_reorder(size, levels = [High, Mid, Low, High])` | `duplicate-name` statically | active |
| enum-reorder-text-levels | Reordering with levels written as text | `enum_reorder(size, levels = ["High", "Low"])` | `type-mismatch`, saying to write `High` | active |
| enum-reorder-twice | Reordering twice | two calls of `enum_reorder` | the last order | active |
| enum-reorder-two-orders-bind | Two orders in bind_rows | `bind_rows(t, s)` where `s` is reordered | `type-mismatch` showing both orders and the `enum_reorder` that settles them | active |
| enum-reorder-two-orders-coalesce | Two orders in ?? | `size ?? other` where `other` is reordered | `type-mismatch` showing both orders and the `enum_reorder` that settles them | active |
| enum-reorder-two-orders-helper | Two orders in a helper | `later(a, b) := if (a < b) b else a` called with two orders | `type-mismatch` showing both orders and the `enum_reorder` that settles them | active |
| enum-reorder-two-orders-if | Two orders in an if | `if (id > 1) size else other` where `other` is reordered | `type-mismatch` showing both orders and the `enum_reorder` that settles them | active |
| enum-reorder-two-orders-less | Two orders beside < | `size < other` where `other` is reordered | `type-mismatch` showing both orders and the `enum_reorder` that settles them | active |
| enum-reorder-two-orders-list | Two orders in a list | `[a, b]` where `a` and `b` have different orders | `type-mismatch` showing both orders and the `enum_reorder` that settles them | active |
| enum-reorder-two-orders-longer | Two orders in pivot_longer | `pivot_longer` of `size` and its reordered copy | `type-mismatch` showing both orders and the `enum_reorder` that settles them | active |
| enum-reorder-unordered-choices | Two listings of an unordered enum | `if`, `??` and `match` over a column and its reordered copy | no error; the first listing sorts | active |
| enum-reorder-unordered | Reordering an unordered enum | `enum_reorder(size, levels = [High, Mid, Low])` on an enum without an order, then `arrange` and `bind_rows` | the new listing sorts; the type is unchanged, so the tables bind and the first listing is kept | active |
| enum-reorder | Sorting before and after a reorder | `arrange(size)`, `enum_reorder(size, levels = [High, Mid, Low])`, `arrange(size)` | the declared order first, then the new one | active |
| enum-stored-values-differ | Repeated stored values | `type Smoker = \| Never = 0 \| Current = 0` | `duplicate-name`: two constructors store one value | active |
| enum-stored-values-one-type | Stored values of one type | `type Smoker = \| Never = 0 \| Current` | type error: `Current` stores its name, and `Never` stores an Int | active |
| enum-stored-values | Stored values of an enum | `type Smoker = \| Never = 0 \| Current = 1`, converted with `Int` and inserted in text | `Int` gives the stored value; text and printing use the constructor name | active |
| enum-summary-beside-single-values | Comparing summarised enums | `max` and `min` of an enum, an enum variable and an `if` over `n()`, compared in `summarize` | the listed order | active |
| enum-unordered-column | Column of an unordered enum | `arrange(size)`, `lag(..., order_by = size)`, `==` and a join on a column of `type Size = \| Low \| Mid \| High` | the listed order of the levels, not the order of the names; a plain `factor` in R | active |
| enum-unordered-compares | An unordered enum in a comparison | `Low < High` on `type Size = \| Low \| Mid \| High` | `type-mismatch`, saying to declare it with `deriving (comparable)` | active |
| enum-unordered-equality | Equality on an unordered enum | `==`, `!=`, `in` and `match` on `type Size = \| Low \| Mid \| High` | they need no order | active |
| enum-unordered-max | The largest value of an unordered enum | `max([High, Low])` on `type Size = \| Low \| Mid \| High` | `type-mismatch`, saying to declare it with `deriving (comparable)` | active |
| enum-unordered-rank | Rank of an unordered enum column | `rank(size, ties = min)` on `type Size = \| Low \| Mid \| High` | `type-mismatch`, saying to declare it with `deriving (comparable)`: a rank says which level is bigger | active |
| enum-unordered-slice-max | The largest rows of an unordered enum column | `slice_max(size, n = 1)` on `type Size = \| Low \| Mid \| High` | `type-mismatch`, saying to declare it with `deriving (comparable)` | active |
| enum-unordered-slice-min | The smallest rows by a computed unordered enum | `slice_min(grade, n = 1)`, where `mutate` computed `grade` from `type Size = \| Low \| Mid \| High` | `type-mismatch`, saying to declare it with `deriving (comparable)` | active |
| enum-unordered-sort | Sorting a vector of an unordered enum | `sort([High, None, Low, Mid])` and a helper that sorts, on `type Size = \| Low \| Mid \| High` | the listed order of the levels | active |
| equality-helper-types | A comparing helper keeps one type | `same({a = 1}, {a = "a"})` where `same(x, y) := x == y` | `type-mismatch` | active |
| field-variants-in-columns | Variants with fields in columns | a column of `type Reading = \| Measured(value: Float) \| Offline` | the constructor and its fields are kept on every target; until then `unsupported-column-type` | pending |
| type-parameter-optional | A type parameter can stand for an optional type | `type Box<a> = \| Boxed(value: a)` matched with `Boxed(Some(v))` | `Boxed(Some(1.5))` and `Boxed(None)` are both `Box<Float?>` | active |

### [Newtypes](types.md#newtypes)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| joining-different-key-types | Joining different key types | `PatientId` joined against `HospitalId` | type error | active |
| joining-one-newtype | Joining one newtype | two tables joined on a `PatientId` declared in both schemas | rows match by the wrapped value | active |
| newtype-column | Newtype columns | a `PatientId` column read with a schema, compared, wrapped and unwrapped in `mutate` | the generated columns hold the base values | active |
| newtype-comparable | A comparable newtype | `<`, `max` and `arrange(desc(...))` with `deriving (comparable)` | the order of the wrapped values | active |
| newtype-has-no-order | A newtype has no order by default | `arrange(customer_id)` on a `PatientId` column | type error: the declaration has no `deriving (comparable)` | active |
| newtype-keeps-refinement | A newtype keeps its refinement | `log(Float(price))` with `type Price = new Float > 0` | accepted: unwrapping gives the refinement back | active |
| newtype-needs-unwrapping | Newtype needs unwrapping | nominal Usd used in `log` without explicit unwrapping | type error; `log(Float(price))` is accepted (newtype-keeps-refinement) | active |
| newtype-over-one-primitive | A newtype wraps one primitive | `type Maybe = new Int?` | type error | active |
| newtype-patterns | Taking a newtype apart | `PatientId(n) := id`, and `match` over a `PatientId` and a refined newtype | the wrapped value is bound; the refinement decides which arms are needed | active |
| newtype-refinement-required | Wrapping needs the refinement | `Price(x)` with `x : Float` and `type Price = new Float > 0` | type error: nothing shows that `x` is positive | active |

### [Dates and times](types.md#dates-and-times)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| datetimes-different-zones | Datetimes in different zones | `DateTime<"UTC">` compared with `DateTime<"Europe/Paris">` | type error | pending |
| fractional-seconds-in-column | Fractional seconds in a time column | a CSV with `09:30:15.250` | `unsupported-column-type` naming the column; nothing is rounded | active |
| stored-date-beside-column | A stored date beside a column | `start := d"2024-01-31"`, then `mutate(due := start + days(id), next := start + years(1), y := year(start))` | a stored date behaves in a table as the literal does | active |
| time-column | Time column | `s \|> mutate(start := t"09:30")` | a table with a `Time` column `start` on every dialect | active |
| time-columns-from-file | Time columns from a file | a CSV with `09:30:00`, `8:05:00` and a missing time | the columns are `Time?`; both spellings are read | active |
| time-columns-in-verbs | Time columns in verbs | `mutate`, `if`, `summarise` and `arrange` over `Time` columns | times compare in clock order, `hour` takes them apart, and `min` and `max` are `Time` | active |
| time-values | Time values | `t"09:30"` and `t"23:59:59"` compared, sorted, taken apart with `hour`, `minute` and `second`, and interpolated | `t"09:30:00"`, `t"23:59:59"`, `TRUE`, `TRUE`, `23`, `59`, `59`, `"at 09:30:00"`, `[t"09:30:00", t"23:59:59"]` | active |

### [Constants](types.md#constants)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| branch-is-constant | A branch is a constant | `floor_date(d"2026-07-04", if (TRUE) "year" else "month")` | the branch that is taken is the unit | active |
| branch-on-data-not-constant | A branch on data is not a constant | a `floor_date` unit from `if` on the number of rows of a table | `needs-constant` | active |
| computed-constant | A computed constant | a `floor_date` unit from a `match` on a record field and a comparison | the value of the `match` | active |
| constant-branch-not-taken | A failing branch that is not taken | `if (length(letters) > 2) letters[3] else "none"` on a vector of two | `"none"` | active |
| constant-builtin-as-value | A builtin that needs a constant is not a function value | `map([p"a.csv"], absolute)` | `needs-constant`: passed as a function, `absolute` would take its path as a parameter | active |
| constant-by-item | Arithmetic over a constant vector | `[1, 2] * 10` used to index a vector | the products are constants | active |
| constant-divisor-zero | A constant divisor of zero | `1 / (n - 3)` where `n` is the length of a vector of three | a static `refinement-required` error | active |
| constant-exp-is-not-constant | A Float that targets compute differently | a `floor_date` unit chosen by `exp(1.0) > 2.0` | `needs-constant` | active |
| constant-fails-in-function | A constant that fails inside a function | `sqrt(pct(5.0) - 1.0)` with `pct(x) := x / 100` | a static `refinement-required` error | active |
| constant-formats-and-units | Constant formats and units | helpers that take a `parse_date` format and a `floor_date` unit | the date is parsed with the format given at the call and floored to the unit given at the call | active |
| constant-from-library-function | A library call with constant arguments is a constant | a `floor_date` unit chosen with `length` | the call decides the unit | active |
| constant-from-own-function | A call with constant arguments is a constant | `floor_date(d"2026-07-04", unit(1))` with `unit(x) := "month"` | the result of the function is the unit | active |
| constant-function-body-not-called | A failing function that is not called | `third(x) := ["a", "b"][3]`, never called | the program checks | active |
| constant-helper-by-item | A helper over a constant vector | `both([TRUE, FALSE], TRUE)` with `both(x, y) := x and y` | one Bool for each item | active |
| constant-helper-whole-vector | A constant helper that reads a whole vector | `above_first([1, 2, 3], [10, 20])` with `above_first(v, x) := x + v[1]` | one Int for each item of `x`; `v` stays whole | active |
| constant-index-outside | A constant index outside its vector | `levels[3]` on a vector of two | a static `wrong-arguments` error | active |
| constant-parameter-given-data | A constant parameter given data | `has(name, other)` where `other` is a column | `needs-constant` at the argument | active |
| constant-parameter-helper-as-value | A helper with a constant parameter as a value | `apply(has, "abc", r"b")` | `needs-constant`: write `fn(x) has(x, r"b")` | active |
| constant-parameter-signature | The signature of a constant parameter | `has(x, p) := str_detect(x, p)` | `(String, constant Regex) -> Bool` | active |
| constant-parameter | A constant parameter | `has(x, p) := str_detect(x, p)` called with a regex and with plain text | each call checks its pattern; the results match the same `str_detect` calls written inline | active |
| constant-presence-by-item | Presence over a constant vector | `v := [-3, None]; some(v)` | one Bool for each item | active |
| constant-through-two-helpers | A constant passed through two helpers | `starts_a(x, p) := has(x, p)` | the inner requirement becomes the outer one: `(String, constant Regex) -> Bool` | active |
| constants-through-bindings | Constants through bindings | `part := "DD"; format := "YYYY-MM-{part}"; unit := "month"`, then `parse_date("2026-07-04", format)` and `floor_date(d"2026-07-04", unit)` | `(d"2026-07-04", d"2026-07-01")`: a name bound to a constant, and a string interpolating constants, are constants | active |
| invalid-constant-to-helper | An invalid constant given to a helper | `day("2026-07-04", "YYYY-mm-DD")` where `day(x, f) := parse_date(x, f)` | the diagnostic that `parse_date` reports for that format, at the argument | active |
| list-item-is-constant | An item of a list is a constant | `parse_date("2026-07-04", formats[1])` where `formats` is a list of formats | the item is the format | active |
| path-depends-on-data | Path piece that depends on data | `s \|> mutate(out := absolute(p"out/{region}.csv"))` | `needs-constant`: a piece that depends on data is not a constant | active |
| pattern-needs-constant | Pattern must be a constant | `map(["a"], fn(p) str_detect("abc", p))` | `needs-constant`: the parameter of a function inside an expression is not a constant, so the pattern cannot be validated statically | active |
| selector-text-from-binding | Selector text through a binding | `prefix := "re"`, then `select(starts_with(prefix))` | the columns starting with `re`: `starts_with`, `ends_with` and `contains` take a constant, as `matches` does | active |

### [Effects](types.md#effects)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| seeded-random-draws | Seeded random draws | `set_seed(0)` then random draws in strict mode | no warning; repeated same-target locked run reproduces draws; cross-target stream equality not required | pending |

### [Bindings](types.md#bindings)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| block-returning-helper | Block that returns a helper | `total := { k := 0; fn(v) sum(v, missing = skip) + k }` called on `[1, None, 3]` and on `[1, 2]` | the binding generalises over the element presence of `v` as a helper does, and `k` is evaluated once: 7 | active |
| captured-name-and-new-column | Captured name against a new column | helper captures lexical `offset`; an earlier mutation adds column `offset` | captured reference remains lexical; explicit column reference sees added column; a genuinely ambiguous fresh name fails | active |
| helpers-capture-by-value | Helpers capture by value | `x := 1; f() := x; x := 2; f()` in script and REPL | 1; failed subsequent binding leaves session unchanged | active |

## Missing values

[Missing values](missing.md)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| count-rejects-missing-key | Count that rejects a missing key | `count(customer_id, missing = error)` over a missing key | `missing-under-error` | active |
| distinct-rejects-missing-key | Distinct that rejects a missing key | `distinct(customer_id, missing = error)` over a missing key | `missing-under-error` | active |
| filter-missing-as-error | Filter with missing as error | `filter(x > 0, missing = error)` with a missing `x` | the run fails with `missing-under-error` | active |
| filter-optional-condition | Filter on an optional condition | filter optional x `[None, -1, 2]` by `x > 0`, `skip` vs `keep` | skip retains `[2]` and present positive type; keep retains `[None,2]` and optional positive type | active |
| grouped-mutate-rejects-missing-key | Grouped mutate that rejects a missing key | `mutate(n := n(), by = customer_id, group_missing = error)` over a missing key | `missing-under-error` | active |
| optional-filter-needs-policy | Optional filter condition needs a policy | `filter(cost > 0.0)` | type error naming `cost`; accepted with `missing = skip` | active |
| summary-missing-as-error | Summary with missing as error | `summarize(s := sum(x), missing = error)` with a missing `x` | the run fails with `missing-under-error` | active |
| summary-rejects-missing-group | Summary that rejects a missing group | `summarize(n := n(), by = customer_id, missing = error)` over a missing key | `missing-under-error`, not a result without those rows | active |

### [Scope](missing.md#scope)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| group-by-column-c | Grouping by a column named c | `mutate(g := mean(a), by = c, missing = keep)` grouped by a column named `c` | the session's checks never collide with a grouping column: each group's mean, missing where the group has a missing `a` | active |
| grouped-mutate-missing-key | Grouped mutate with a missing key | grouped mutate x `[2,9,4]`, key `[A,None,A]`, `m = mean(x), y = x + 1, missing = skip` | m `[3.0,None,3.0]`, y `[3,10,5]`; three rows | active |
| keeping-missing-group | Keeping a missing group | `summarize(m := mean(x), by = region, missing = skip, group_missing = keep)` with `(None,1),(None,None),(A,3)` | missing-region group retained with mean 1; A mean 3 | active |
| skipping-missing-group | Skipping a missing group | grouped mutate with required x, missing grouping key and `group_missing = skip` | group-dependent result optional and excluded row None; row count unchanged | active |

### [Results](missing.md#results)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| any-all-by-group | Any and all under each policy | `any(b)` and `all(b)` by group, with `missing = skip` and `missing = keep` | skip reduces the present values and is never missing; under keep a decisive value wins, and otherwise a missing one gives `None` | active |
| any-all-of-no-rows | Any and all of an empty table | `summarize(some_big := any(x > 1), all_big := all(x > 1))` on no rows | one row, `FALSE` and `TRUE`; both are `Bool`, not `Bool?` | active |
| any-all-of-vectors | Any and all of a vector | `any` and `all` of vectors with a missing item, and of no items | the rules of a column; with no items `any` is `FALSE` and `all` is `TRUE` | active |
| any-in-helper | Any inside a helper | `has_big(x) := any(x > 3)` used in a grouped `mutate` | the helper needs no policy on a required column, and every row of a group gets that group's answer | active |
| any-missing-under-error | Any stops on a missing value under error | `any([TRUE, None], missing = error)` | `missing-under-error`, though `TRUE` would decide the result | active |
| any-policy-of-caller | Any in a helper under the caller's policy | `some_true(x) := any(x)` called with `missing = skip` and with `missing = keep` | the types of `any` written in place: `Bool` under skip, `Bool?` under keep | active |
| count-optional-bool-vector | Counting a Bool vector with a missing item | `mean([TRUE, None], missing = skip)` and `sum([TRUE, None], missing = keep)` | `(1.0, None)`: a missing Bool stays missing when it is counted | active |
| mean-of-optional-ints | Averaging integers with a missing item | `mean([1, None], missing = skip)` | `1.0`: converting a missing Int to Float leaves it missing | active |
| products-per-group | Products per group | `prod(x, missing = skip)` per group, with a group that has no present value | a `Float` product per group, and `None` where no value is present | active |
| reduction-beside-another-vector | A reduction beside a different vector | `x - median(y)` | `[Float?]`: `y` may be empty while `x` is not | active |
| reduction-beside-its-vector | A reduction beside the vector it reads | `x - median(x)` and `median(abs(x - median(x)))` over `[1.0, 2.0, 4.0]` | `[-1.0, 0.0, 2.0]`, whose entries are all present, so the outer `median` needs no policy | active |
| sum-overflow-under-keep | A kept missing value before an overflowing sum | `sum(x, missing = keep)` over a group whose present values overflow and one item is missing | `None`: the missing value decides the result, so there is no sum to overflow | active |

## Tables

### [Verbs](tables.md#verbs)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| count-empty-table | Count of an empty table | `summarize(n := n())` on an empty table | one row, `n = 0`; with `by =`, zero rows | active |
| count-rows | Count | `count(region)` | one row per region with its row count `n : Int` | active |
| distinct-keeps-one-missing-row | Distinct keeps one missing row | `distinct(x, missing = keep)` with several `None` | one `None` row; `n_distinct` counts it once | active |
| distinct-keeps-only-columns | Distinct keeps only its columns | `distinct(id)` with rows `(1,40),(1,41)` | only id column, one row containing 1 | active |
| groups-fixed-at-verb-entry | Groups fixed at verb entry | explicitly mutate grouping column then compute grouped mean | group membership fixed at verb entry | active |
| later-mutate-sees-earlier | Later mutate arguments see earlier ones | `mutate(a := revenue + 1.0, b := a * 2.0)` | `b` uses the new `a` | active |
| later-summaries-see-earlier-ones | Later summaries see earlier ones | `summarize(total := sum(revenue), count := n(), average := total / count, spread := max(revenue) - average, by = region)` | later summaries see earlier ones as group values: North 400.0, 2, 200.0, 100.0 | active |
| mutate-replaces-in-place | Mutate replaces a column in place | `mutate(revenue := revenue + 1.0)` | `revenue` replaced in place | active |
| other-columns-outside-select | Three dots outside select | `t \|> filter(...)` | `unsupported-feature`: a bare `...` belongs to `select` | active |
| rename-columns | Rename | `rename(income := revenue)` | column renamed in place, values unchanged | active |
| rename-keeps-key-place | Renaming a key column with select | `select(..., id := b)` on a table with the key `b` | the same as `rename(id := b)`: the column stays where it was, and the key and the order follow its new name | active |
| rename-needs-new-name | rename without a new name | `t \|> rename(b)` | `wrong-arguments`: every column in `rename` is written `new := old` | active |
| select-every-other-column | Every other column in select | `t \|> select(c, ..., first := a)` | `c` first, then every other column in its place, with `a` under its new name | active |
| table-in-cell-through-helper | Table in a cell through a helper | a helper `keep_as(value) := Table([{key = "a", value = value}])` given a table | `unsupported-column-type`, as without the helper | active |
| table-in-cell | Table in a cell | `mutate(y := t)` with a table `t` | `unsupported-column-type`: a cell never holds a table | active |
| table-in-record-cell | Table in a cell of a constructed table | `Table([{key = "a", groups = Table([{y = 1}])}])` | `unsupported-column-type`, as for a computed column | active |

### [Records and vectors in cells](tables.md#records-and-vectors-in-cells)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| cell-ambiguous-missing-record | Optional record whose fields are all optional | `{x: Int?}?` in a cell | `unsupported-column-type`: R cannot tell a missing record from missing fields | active |
| cell-computed-record | Computed record in a column | `mutate(r := {x = id, y = 2})` | a record in each row | pending |
| cell-deep-field-path | Path through nested records | `place.point.lat * 2.0` | plain dots at any depth, in any row computation | active |
| cell-enum-field | Enum inside a record in a cell | `{size = Small}` in a cell | the enum, as in a column | pending |
| cell-field-order | Records in cells with fields in another order | `{y = 2, x = 1}` after `{x = 1, y = 2}` | one type; the first record sets the order | active |
| cell-field-path | Field of a record in a cell | `mutate(login := owner.login, site := owner.site)` | each row's field; `site` stays optional | active |
| cell-group-by-record | Record as a grouping key | `summarize(n := n(), by = owner)` | `unsupported-feature`: a field groups, a whole record does not | active |
| cell-join-by-record | Record as a join key | `inner_join(other, by = owner)` | `unsupported-feature`: a field joins, a whole record does not | active |
| cell-join-record | Record column of a joined table | `left_join` that finds no match | the missing record gives missing fields | active |
| cell-missing-item | A missing item in a vector in a cell | `Table([{tags = ["a", None]}, {tags = ["b"]}])` | the items may be missing, and the vectors may not | active |
| cell-missing-record | Field of a missing record in a cell | `owner.login` where a row has no owner | `None`, and the field is optional | active |
| cell-missing-vector | A missing vector beside vectors in a literal table | `Table([{tags = None}, {tags = ["a"]}, {tags = []}])` | the column may be missing, and a missing vector stays apart from an empty one | active |
| cell-rename-field | A field path given to rename | `rename(name := owner.name)` | `unsupported-feature`, naming `mutate` | active |
| cell-select-others | A field path beside every other column | `select(..., name := owner.name)` | `unsupported-feature`, naming `mutate` | active |
| cell-values-kept | Records and vectors beside other columns | `filter` and `arrange` by another column | each cell stays with its row, an empty vector included | active |
| cell-vector-length | Vector in a cell as a value | `mutate(n := length(tags))` | the number of items in each row | pending |
| optional-record-field-path | Path through an optional record | `person.home.city` with a missing `home` | `None` for a missing record at any depth | active |
| select-field-path | Field path in `select` | `select(id, login := owner.login)` | the field, under its new name | active |

### [Column names](tables.md#column-names)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| binding-and-column-share-name | Binding and column with the same name | `revenue := 3.0` then `mutate(a := revenue)` on a table with `revenue` | ambiguity error; `$revenue` and `^revenue` accepted | active |
| column-declared-with-equals | Column declared with = | `mutate(r = x + 1)` declares a column with `=` | `wrong-arguments` naming `:=` | active |
| columns-named-by-and-missing | Columns named by and missing | `mutate(by := region, missing := revenue * 2.0, top := max(revenue), by = region)` | `:=` declares columns named `by` and `missing` without quoting while `by = region` still groups | active |
| earlier-summary-and-input-column | Earlier summary and input column | `summarize(revenue := mean(revenue), twice := ^revenue * 2.0, raw := sum($revenue))` | `^` names the earlier summary and `$` the input column: 162.5, 325.0, 650.0 | active |
| helper-and-column-share-name | Helper and column with one name | a helper `revenue(x) := x` and a column `revenue` referenced bare in `mutate` | `ambiguous-name`: any binding of the name, not only a value, makes the bare name ambiguous | active |
| overflow-under-reused-name | An overflowing sum named like its column | `summarize(x := sum(x), by = g)` where the two values of `x` in a group add up past the largest `Int` | `arithmetic-overflow`: the check reads the original column | active |
| quoted-reserved-names | Quoted reserved column names | `` mutate(`missing` := none(x), `by` := region, by = region) `` | output columns named missing and by; grouping uses input region; duplicate decoded output names rejected; formatter preserves required quotes | active |
| summary-reuses-column-name | A summary named like the column it reads | `summarize(x := mean(x), total := sum($x), by = g)`, and the two measures the other way round | both sums add the original column | active |
| summary-shadowing-input-column | Summary shadowing an input column | `summarize(revenue := mean(revenue), s := sum(revenue))` where revenue is also an input column | `ambiguous-name`: a later bare reference could be the input column or the earlier summary | active |
| unknown-column-suggestions | Unknown column with suggestions | `select(typo)` | unknown column, with suggestions | active |

### [Selectors and across](tables.md#selectors-and-across)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| across-name-collision | Across name collision | `mutate(across(score_a, (mean, sd), names = "score_b"))` | `duplicate-name` | active |
| across-name-template | Across with a name template | `summarize(across([score_a, score_b], fn(x) max(x) - min(x), names = "{col}_range"), by = year)` | the template names the results of an anonymous function | active |
| across-names-function | Across names the function | `mutate(across([score_a], (mean, max), names = "{fn}_of_{col}"))` | columns `mean_of_score_a` and `max_of_score_a` | active |
| across-no-matching-column | Across with no matching column | `mutate(across(starts_with("missing_"), mean))` | a no-op | active |
| across-reads-entry-stage | Across reads the entry stage | `mutate(across([score_a, score_b], fn(x) x + score_a))` | both results read `score_a` as it was before the call | active |
| across-row-empty-table | Across a row of an empty table | `filter(quiz1 > 100) \|> mutate(m := across_row([quiz1, quiz2], median))` | no rows | active |
| across-row-enum-column | An enum column cannot be reduced across a row yet | `t \|> mutate(m := across_row([a, b], n_distinct))` over enum columns | a check-time error | active |
| across-row-equal-floats | The mean of a row of equal floats | `across_row([a, b, c], mean)` over `0.1, 0.1, 0.1`, with and without missing values | exactly `0.1`, which a sum in one pass misses by one digit | active |
| across-row-every-reduction | Every reduction on the columns of a row | `across_row([a, b, c], fn(x) sum(x))` and every other reduction | each reduction of the values of the row; `n()` counts the selected columns | active |
| across-row-function | Across a row with a function | `across_row(starts_with("quiz"), fn(x) max(x) - min(x))` | the function reads the values of one row, also through a helper | active |
| across-row-in-filter | Across a row in filter | `filter(across_row(starts_with("quiz"), min) >= 7)` | it is an ordinary column expression | active |
| across-row-in-table-helper | Across a row in a helper of any table | `averaged(t) := t \|> mutate(m := across_row(where(is_number), mean))` | the selection uses the columns of each table | active |
| across-row-inside-reduction | Across a row inside a reduction | `summarize(total := sum(across_row(starts_with("quiz"), sum)))` | the row is reduced first, then the column | active |
| across-row-int-range | A row whose sum leaves the Int range | `across_row([a, b], sum)` over 9007199254740991 and 1 | `arithmetic-overflow` | active |
| across-row-mean | Across a row | `mutate(m := across_row(starts_with("quiz"), mean))` | the mean of each row | active |
| across-row-missing-policies | Across a row with missing values | `across_row([a, b, c], fn(x) sum(x, missing = skip))` | the policy applies to the values of each row | active |
| across-row-mixed-types | Across a row of text and numbers | `across_row([name, quiz1], max)` | `type-mismatch` | active |
| across-row-needs-policy | Across a row that can be missing | `across_row([a, b], sum)` | `missing-policy-required` | active |
| across-row-needs-reduction | Across a row without a reduction | `across_row([quiz1, quiz2], fn(x) x + 1)` | `scalar-required` | active |
| across-row-other-types | Across a row of text, dates and conditions | `across_row([d, e], fn(x) max(x, missing = skip))` | every reduction works on the values of a row | active |
| across-row-reductions-keep | Every reduction on a row with its missing values | `across_row([a, b, c], fn(x) sum(x, missing = keep))` and every other reduction | a missing value makes most results missing; `first`, `last` and `n_distinct` read it as a value | active |
| across-row-reductions-skip | Every reduction on a row without its missing values | `across_row([a, b, c], fn(x) sum(x, missing = skip))` and every other reduction | missing values are left out; `n()` still counts every selected column | active |
| across-row-selects-nothing | Across a row with no matching column | `across_row(starts_with("exam"), mean)` | `invalid-selector` | active |
| across-row-window | Across a row with a window function | `across_row([quiz1, quiz2], fn(x) max(lag(x), missing = skip))` | `unsupported-feature` | active |
| across-row-within-groups | Across a row within groups | `mutate(total := across_row(where(is_number), sum), by = year)` | the implicit selection excludes `year` | active |
| across-several-functions | Across with several functions | `summarize(across(starts_with("score_"), (mean, max)), by = year)` | columns named `{col}_{fn}`, in column then function order | active |
| across-with-selector | Across with a selector | `mutate(across(starts_with("score_"), rescale))` | one checked expression per selected column, each keeping its name | active |
| across-within-groups | Across within groups | `mutate(across(where(is_number), fn(x) x - mean(x)), total := score_a + score_b, by = year)` | the implicit selection excludes `year`; later arguments see the outputs | active |
| exclude-column-list | Excluded vector of columns | `select(-[x, z])` | the same as `select(-x, -z)` | active |
| exclude-key-in-helper | Excluded key parameter of a helper | `without(data, key) := data \|> select(-key)` and `select(-[key, x])` | the key is the column named at the call | active |
| exclude-list-from-range | Excluded vector after a range | `select(k:z, -[x, y])` | the range without the two columns | active |
| exclude-list-in-across | Excluded vector in across | `mutate(across(-[k, z], fn(v) v * 10))` | every other column changes | active |
| exclude-list-in-pivot | Excluded vector in pivot_longer | `pivot_longer(cols = -[k, z], names_to := name, values_to := value)` | the other two columns become rows | active |
| exclude-list-needs-names | Excluded vector with a selector in it | `select(-[starts_with(\"x\")])` | `invalid-selector`: the vector holds column names | active |
| exclude-list-unknown-column | Excluded vector with an unknown column | `select(-[x, w])` | `unknown-column` | active |
| regex-name-in-matches | Regex bound to a name in matches() | `first := r"^x$"`, then `s \|> select(matches(first))` | the column `x` only: the name stands for its pattern, not a column | active |
| repeated-selection | Repeated selection | `select(score_a, year:score_b, copy := score_a)` | `score_a` once, where it was first selected, and a renamed copy | active |
| select-by-regex | Select by regular expression | `select(matches(r"^c[a-z]+$"))` | the columns whose names match the regular expression, in schema order | active |
| select-by-substring | Select by substring | `select(contains("e"))` | the columns whose names contain `e`, in schema order | active |
| select-by-suffix | Select by suffix | `select(ends_with("st"))` | the columns whose names end with `st`, in schema order | active |
| select-column-range | Selection by column range | `select(region:cost)` | inclusive range in schema order | active |
| selecting-no-columns | Selecting no columns | select no columns from a three-row table | zero columns, three rows, n() = 3 | only r-dplyr |

### [Keys and joins](tables.md#keys-and-joins)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| anti-join | Anti join | `anti_join` with a missing key | left rows without a match, including the row whose key is missing | active |
| col-names-after-verbs | Column names after verbs | `col_names(t \|> mutate(z := x + y) \|> select(-x))` | the names in column order | active |
| col-names-as-selector | Column names as a selector | `select(t, col_names(t))` | `invalid-selector`: a computed name does not select | active |
| col-names-as-value | Column names function as a value | `f := col_names` | `not-a-value` | active |
| col-names-in-helper | Column names in a helper that takes any table | `last_name(t) := col_names(t)[n_col(t)]`, called on two tables | the names of the table at each call | active |
| col-names-no-columns | Column names of a table without columns | `col_names(t \|> select(-k, -x, -y))` | an empty vector | active |
| col-names-own-binding | Own function named col_names | `col_names(x) := x + 1` | the program's own function is called | active |
| column-names-other-spelling | Other spelling of col_names | `column_names(t)` | the same as `col_names(t)` | active |
| full-join-differently-named-keys | Full join with differently named keys | full join with left key `customer_id` and right key `id`, right-only required keys 0, 3 and 2 | right-only keys are coalesced into `customer_id`; unmatched non-key columns are `None` | active |
| full-join | Full join | `full_join` with a missing key and unmatched rows on both sides | every row of both tables; the key coalesced; a missing key never matches | active |
| inner-join-coverage-both-sides | Inner join coverage of both sides | `inner_join` with `unmatched = error` where every left row matches but a right row does not | join-keys: an inner join needs coverage of both sides | active |
| inner-join-coverage-inputs | Inner join coverage on the inputs | `inner_join` with `unmatched = error` where each side has a key the other lacks | join-keys: coverage is checked on the inputs, not on the matched rows | active |
| inner-join | Inner join | `inner_join` with a missing key and unmatched rows | only matched rows; a missing key never matches | active |
| join-duplicated-non-key | Join with a duplicated non-key column | join with a duplicated non-key column | type error | active |
| join-key-named-twice | Join key named twice | `left_join(l, r, by = [a, a])` | `join-keys` | active |
| join-non-key-needs-relationship | Join on a non-key needs a relationship | `left_join` on a non-key without `relationship` | type error | active |
| join-numeric-key-types | Join keys of different numeric types | `Int` key joined to a `Float` key | `join-keys`: keys are never promoted | active |
| join-optional-key-without-policy | Join on an optional key without a policy | `left_join` on an optional key with no `missing =` | `missing-policy-required` | active |
| join-rejects-missing-keys | Join that rejects missing keys | `left_join` with `missing = error` over a missing key | `missing-under-error` | active |
| join-takes-no-keep-policy | Join takes no keep policy | `left_join` with `missing = keep` | `wrong-arguments`: a missing key never matches | active |
| join-under-file-default | Join under a file default | `set missing = skip`, then `inner_join` on an optional key | the join takes the lexical default | active |
| join-without-keys | Join on no columns | `left_join(l, r, by = [])` | `join-keys` | active |
| left-join-coverage | Coverage of a left join | left join with unmatched left order, `unmatched = error` | coverage error; unrelated unused right rows alone do not fail | active |
| left-join-missing-keys | Left join with missing keys | `left_join` with missing keys and unmatched rows | missing keys never match; right columns optional | active |
| literal-key-column | Literal key column | `mutate(customer_id := 1)` then `left_join` on `customer_id` against an `Int` key | accepted: the literal column is `Int`, the same type as the key | active |
| lookup-by-key | Lookup by key | `lookup(customers, customer_id = 7)` on a key, then on a non-key | a `{...}?` row; type error | active |
| lookup-by-quoted-key | Lookup by a quoted key | ``lookup(t, `Department ID` = 33)`` on that key | the row, as for an unquoted key | active |
| lookup-duplicate-key | Lookup by a key that the data repeats | `lookup(t \|> assert_key(id), id = 1)` where two rows share `id` | `not-a-key` when the program runs, not the first of the two rows | active |
| lookup-on-non-key | Lookup by a column that is not a key | `lookup(customers, name = "Ada")`, where nothing shows that `name` is a key | `not-a-key` | active |
| lookup-row-bounds-range | A looked-up row bounds a range | a helper that looks up a row and sums `1..row.size`, over a size of 3 | 6: the row stays bound inside the helper | active |
| many-to-one-relationship-violated | Many-to-one relationship violated | `left_join(r, by = d, relationship = many_to_one)` where a matched right key repeats | the run fails with `join-relationship` before output | active |
| n-col-as-value | Column count function as a value | `f := n_col` | `not-a-value` | active |
| n-col-in-verb | Column count inside a verb | `add_width(t) := t \|> mutate(width := n_col(t))` | the count before the verb | active |
| n-col-of-number | Column count of a number | `n_col(5)` | an error: it takes a table | active |
| n-col-through-helpers | Column count through two helpers | `width(t) := n_col(t)` and `twice(t) := width(t) * 2` | a helper may call another that takes any table | active |
| one-to-one-relationship-duplicates | One-to-one relationship with duplicates | `relationship = one_to_one` with duplicate matching keys | cardinality error before output | active |
| optional-and-required-keys | Optional and required keys of one type | required `customer_id` joined to optional `customer_id` with `missing = skip` | compatible keys; a missing key never matches | active |
| relationship-constrains-matches-only | Relationship constrains matches only | `full_join(r, by = d, relationship = one_to_many)` where an unmatched left key repeats | accepted: the relationship constrains matching rows only | active |
| renaming-key-column | Renaming a key column | rename the right key, then join on the new name without a relationship | the key survives the rename, so no relationship is needed | active |
| replacing-key-column | Replacing a key column | replace the right key by a constant, then join without a relationship | `join-relationship`: the replaced column is no longer a key | active |
| right-join-key-type | Right join key type | `right_join` of an optional left key with a required right key, then `filter` on the key | the key takes the right key's type, so it is required and the filter needs no missing policy | active |
| right-join | Right join | `right_join` with an unmatched right row | every right row kept; left columns optional | active |
| semi-join | Semi join | `semi_join` with a missing key | left rows with a match, left columns only | active |
| two-keys-anti | Anti join on two columns | `anti_join(l, r, by = [a, b])` | the rows without a match on both | active |
| two-keys-full | Full join on two columns | `full_join(l, r, by = [a, b], relationship = one_to_one)` | rows match when both columns are equal, and one column may repeat | active |
| two-keys-missing-error | Missing component of a join key is an error | `left_join(l, r, by = [a, b], missing = error, relationship = one_to_one)` | `missing-under-error` when the program runs | active |
| two-keys-missing-needs-policy | Optional component of a join key without a policy | `left_join(l, r, by = [a, b], relationship = one_to_one)` | `missing-policy-required` | active |
| two-keys-missing | Missing component of a join key | `left_join(l, r, by = [a, b], missing = skip, relationship = one_to_one)` | a key with a missing component matches nothing | active |
| two-keys-not-proved | Uniqueness of more columns than the join uses | `left_join(l, totals, by = a)` after `summarize(..., by = [a, b])` | `join-relationship`: `a` alone may repeat | active |
| two-keys-one-proved | Uniqueness of one of two join keys | `left_join(l, totals, by = [a, b])` where `a` alone is unique | no `relationship` is needed | active |
| two-keys-proved | Two columns proved unique | `left_join(l, totals, by = [a, b])` after `summarize(..., by = [a, b])` | no `relationship` is needed | active |
| two-keys-renamed | Join on two columns, one with another name | `inner_join(l, r, by = [a, (b == code)], relationship = one_to_one)` | the left names are kept | active |
| two-keys-repeated | Repeated combination of join keys | `left_join(l, twice, by = [a, b], relationship = many_to_one)` | `join-relationship`: the right table has the matching combination twice | active |
| two-keys-signed-zero | Signed zeros in a repeated combination of join keys | `left_join(l, r, by = [a, x], relationship = many_to_one)` | `join-relationship`: `0.0` and `-0.0` are one key | active |
| two-keys-swapped | Join on two columns whose names are swapped | `left_join(l, r, by = [(a == b), (b == a)], relationship = one_to_one)` | each left column is compared with the right column of the other name | active |
| two-keys-types | Second join key with another type | `left_join(l, r, by = [a, (b == w)])` | `join-keys` | active |
| two-keys-unmatched | Rows with no match on two columns | `left_join(l, r, by = [a, b], relationship = one_to_one, unmatched = error)` | `join-keys`: `a` alone matches, but not both | active |

### [Reshaping and combining](tables.md#reshaping-and-combining)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| bind-different-columns | Row bind with different columns | row bind `{id:Int, x:Int}` with `{id:Int, y:Float}` | schema id:Int, x:Int?, y:Float?; missing cells added | active |
| bind-incompatible-columns | Row bind of incompatible columns | bind a table whose `v` is `Int` with one whose `v` is `String` | `type-mismatch` that names the column | active |
| bind-promotes-int-to-float | Row bind promotes Int to Float | bind a table whose `v` is `Int` with two whose `v` is `Float` | `v` is `Float`; every row of every table, with no key and no order | active |
| complete-enum-levels-in-groups | Enum levels inside groups | `complete(size, by = g)` | every group has every level | active |
| complete-fills-absent-rows | Complete fills absent rows | complete January and March cases to months `1..3` | February row created with None; fill changes only new cells by default | active |
| complete-fills-existing-gaps | Complete fills existing gaps on request | `complete(k, fill = {v = 0}, explicit = all)` where a retained cell is None | the retained None becomes 0 and the column is present | active |
| complete-inside-groups | Complete inside groups with fill | `complete(month := 1..3, by = site, fill = {cases = 0})` | each site has three months, and new cells hold 0 | active |
| complete-keep-enum-with-missing | Complete with keep over an enum with a missing row | `complete(size, fill = {n = 0}, missing = keep)` where a row has no size | the missing row matches `None`, so only the absent level is added | active |
| complete-keep-enum-without-missing | Complete with keep over an enum without a missing row | `complete(size, fill = {n = 0}, missing = keep)` on an optional enum column where every row has a size | a row for the absent level and one for `None` | active |
| complete-observed-range | Complete a range within each group | Fill gaps between the first and last year at each site | Only the first site has a gap | active |
| complete-over-enum-levels | Complete over enum levels | `complete(size, fill = {n = 0}, missing = skip)` on an optional enum column | a row for every level; the row without a size stays | active |
| complete-retains-skipped-rows | Complete retains rows its domains skip | `complete(m := 1..2, by = g, missing = skip)` where a row has no `g` | the row stays, and no combination is made from it | active |
| complete-widens-bound-integers | Complete widens a bound integer vector | Complete Float doses from integer lengths | The domain matches the existing dose and adds the second dose | active |
| complete-widens-observed-range | Complete widens a range read from Int columns | Complete a Float column from the range of an Int column in each group | The range matches stored doses and adds the absent one | active |
| computed-domain-form | A domain read from the table is a range or a list | Choose between a range and a list with `if` in each group | `unsupported-feature`: a domain that reads the table is a range or a list | active |
| domain-declares-its-column | A domain written with = | `expand(site, year = 2020..2021)` | `wrong-arguments`: a domain declares its column, so it takes `:=` | active |
| duplicate-pivot-cell | Duplicate pivot cell | `pivot_wider` duplicate id/level cell; explicit `values_fn = sum` | error without aggregation; sum with aggregation | active |
| duplicate-pivot-without-reduction | Duplicate pivot cell without a reduction | the same pivot without `values_fn` | `duplicate-pivot-cell` | active |
| expand-crosses-columns | Expand crosses the values of columns | `expand(site, month)` on two sites and two months | all four combinations, unique on both columns | active |
| expand-empty-observed-range | An empty table has no observed range | Expand a range on an empty input | No combinations are generated | active |
| expand-keep-enum-with-missing | Keep over an enum with a missing row | `expand(size, missing = keep)` where a row has no size | every level and `None` | active |
| expand-keep-enum-without-missing | Keep over an enum without a missing row | `expand(size, missing = keep)` on an optional enum column where every row has a size | every level and `None`, so the rows do not depend on the data | active |
| expand-observed-enum | observed on an enum keeps observed levels | `expand(observed(size))` and `expand(observed(size), missing = skip)` | only the observed levels | active |
| expand-over-enum-levels | Expand over enum levels | `expand(size, year := 2025..2026)` where no row holds `Mid` | complete Cartesian product, including the unobserved level | active |
| expand-over-missing | Expand over missing values | `expand(g, m, missing = skip)` where both columns can be missing | missing values leave each domain, and the output is present | active |
| observed-domain-overflow | A domain read from a column can overflow | Complete with one more than the largest Int in a group | `arithmetic-overflow`: the sum is outside the range of Int | active |
| observed-keeps-combinations | observed keeps observed combinations together | `expand(observed(site, month), year := [2020, 2021])` | each observed pair with each year | active |
| optional-domain-needs-policy | A domain that can be missing needs a policy | `expand(g, m)` where `g` can be missing | `missing-policy-required` | active |
| pivot-cell-duplicate-at-run | Duplicate pivot cell at run time | `pivot_wider(names_from = k, values_from = v, levels = [a, b])` where two rows share an id and a key | the run fails with `duplicate-pivot-cell` | active |
| pivot-fill-reads-binding | A pivot fill reads a binding | `pivot_wider(..., values_fill = n)` | absent cells hold the binding's value | active |
| pivot-fills-absent-cells | Filling absent pivot cells | `values_fill = 0` where one cell is absent and another holds `None` | only the absent cell is filled | active |
| pivot-id-columns | Pivot id columns | `id_cols =` naming some of the remaining columns, and naming none | one row per id combination; one row without ids | active |
| pivot-level-of-another-type | Pivot level of another type | `levels = ["Height"]` for an enum | `pivot-shape` statically | active |
| pivot-levels-from-enum | Pivot levels from an enum | `pivot_wider(names_from = k, values_from = v)` where `k` is an enum and only `Height` is observed | both output columns in declared order; the missing Weight cell is `None` | active |
| pivot-longer-promotes-values | Pivot longer promotes values | `pivot_longer` over integer and float measurements | common Float with exact checked promotion | active |
| pivot-longer-selects-nothing | Pivot longer with a selector that matches nothing | `cols = starts_with("lab")` with no such column | `pivot-shape` | active |
| pivot-longer-with-selector | Pivot longer with selectors | `cols = -name`, then `cols = [quiz1:exam, starts_with("quiz")]` | every other column; `quiz1`, `exam` and `quiz2`, each once | active |
| pivot-longer | Pivot longer | `pivot_longer(cols = [x, y], names_to := k, values_to := v)` | one row per cell: the column name in `k`, its value in `v` | active |
| pivot-reduction-over-missing | Pivot reduction over missing values | `values_fn = sum` over a value column that can be missing, with no policy | `missing-policy-required` | active |
| pivot-stated-enum-levels | Stated enum pivot levels | `pivot_wider(..., levels = [Weight, Measure.Height])` | columns in the stated order | active |
| pivot-wider | Pivot wider | `pivot_wider(names_from = k, values_from = v, levels = [a, b])` with an absent cell | one row per id; the absent cell is `None` | active |
| records-with-different-fields | Records with different fields | `Table([{a = 1}, {b = 2}])` | `type-mismatch` that lists the first record's fields | active |
| skipped-group-domain-overflow | A skipped group does not compute its domain | Expand with a domain that would overflow only where the group is missing | The skipped group reports no overflow | active |
| supplied-domain-reads-binding | A supplied domain reads a binding named like a column | `complete(k := [^k, 1], fill = {v = n})` beside a binding `k` | the binding supplies the value | active |
| table-with-missing-fields | Table from records with missing fields and bindings | records whose fields hold `None`, a date, a binding and a field order of their own | fields match by name, a field that holds `None` is optional | active |
| unlisted-pivot-level | Unlisted pivot level | `pivot_wider(names_from = k, values_from = v, levels = [a])` where a key is not a level | the run fails with `pivot-shape` | active |
| unnest-drops-empty | Unnest a vector and drop empty ones | `unnest(tags, empty = drop)` | one row for each item; a row with an empty vector is left out | active |
| unnest-keeps-empty | Unnest a vector and keep empty ones | `unnest(tags, empty = keep)` | a row with an empty vector stays, with a missing item | active |
| unnest-keeps-missing | Unnest and keep missing vectors | `unnest(tags, empty = drop, missing = keep)` | a missing vector gives one row, an empty one gives none | active |
| unnest-keeps-order | A total order survives unnest | `arrange(desc(id)) \|> unnest(tags, empty = drop)`, then `slice_head(n = 2)` | the sort ties on no row, so the order of the items is decided | active |
| unnest-missing-beside-vector | A missing vector beside one that is present | `unnest(names, sizes, empty = drop, missing = keep)` | `length-mismatch`, naming the vector that is missing | active |
| unnest-missing-error | Unnest with missing vectors as an error | `unnest(tags, empty = drop, missing = error)` | `missing-under-error` | active |
| unnest-needs-empty | Unnest without saying what an empty vector does | `unnest(tags)` | `wrong-arguments`, which asks for `empty =` | active |
| unnest-needs-policy | Unnest vectors that may be missing | `unnest(tags, empty = drop)` where `tags` is optional | `missing-policy-required` | active |
| unnest-nested-vectors | Unnest one level of nested vectors | `unnest` twice on `[[Int]]` | each call opens one level | active |
| unnest-pairs-columns | Unnest two columns in pairs | `unnest(names, sizes, empty = drop)` | the first item of one beside the first of the other | active |
| unnest-records | Unnest a vector of records | `unnest(place, empty = keep)`, then paths into the records | each record keeps its fields, and a path is optional where the vector was empty | active |
| unnest-scalar-column | Unnest a column without vectors | `unnest(id, empty = drop)` | `type-mismatch` | active |
| unnest-skips-before-pairing | Skip a missing vector before pairing | `unnest(names, sizes, empty = drop, missing = skip)` | the row with a missing vector is left out | active |
| unnest-skips-missing | Unnest and skip missing vectors | `unnest(tags, empty = keep, missing = skip)` | a missing vector gives no row, an empty one gives one | active |
| unnest-unequal-lengths | Unnest vectors of different lengths | `unnest(names, sizes, empty = drop)` with 2 names and 1 size | `length-mismatch`; nothing is repeated to fill the gap | active |

### [Reading and writing](tables.md#reading-and-writing)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| absolute-path | Absolute path | `absolute(p"data/sales.csv")` in a project at `C:/work/survey` | `"C:/work/survey/data/sales.csv"`: `/` separators, symbolic links not followed, the file need not exist | pending |
| csv-declared-text | Declared text is read exactly | a CSV column declared `String` that holds `1.5` and `nan` | the exact text `nan`, not a missing value | active |
| csv-empty-and-missing-text | Empty strings and missing values in CSV | write/read required empty string and optional None to CSV | quoted empty string stays present; unquoted empty remains missing | pending |
| csv-fields-empty-or-malformed | CSV fields that are empty or malformed | malformed numeric CSV field; quoted empty text; unquoted empty field; large exact integer | schema error; present empty string; None; exact integer | pending |
| declared-column-all-empty | Declared column with only empty cells | `read_csv(..., schema = {id: Int, score: Int?})` where every `score` cell is empty | accepted: an empty cell parses as any declared type, so `score : Int?` holds only missing values | active |
| declared-schema-without-rows | Declared schema with no rows | `read_csv(..., schema = {id: Int, when: Date})` on a file with a header and no rows | accepted: with no values every column parses as declared; an empty `{id: Int, when: Date}` table | active |
| enum-schema-unknown-value | Unknown value in an enum column | a file with `Huge` in a column declared `Size` | `parse-failure` when the column is read | active |
| enum-schema | Enum columns in a schema | `read_csv(..., schema = {id: Int, size: Size?, smoker: Smoker})` with stored values `0` and `9` | files hold stored values; the columns hold the enums and their order | active |
| infinity-float-column | Infinity in a float column | source file with infinity in a float column | read fails | pending |
| input-not-found | Input that cannot be found | `read_csv(p"conformance/data/sale.csv")` | `unreadable-input` naming the path as written, the resolved path, the root, and the closest existing name `sales.csv` | active |
| nan-float-column | NaN in a float column | source file with NaN in a float column | read as `None` | pending |
| project-root | Root is the project, not the working directory | a program in `analysis/` of a project reading `p"data/sales.csv"` | reads `data/sales.csv` under the directory holding `rupam.toml`: in the REPL and `rupam run` from any directory, and in the generated script run from inside the project | pending |
| row-id-captures-position | Row id captures source position | `read_csv(..., row_id = position)` | a one-based `position` for each row, in file order | pending |

### [Order](tables.md#order)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| first-within-groups | First within groups | `arrange(a) \|> summarize(f := first(a, missing = keep), by = d)` | accepted: only rows of one group must not tie | active |
| head-unordered-table | Head of an unordered table | `slice_head(n = 5)` on an unordered table | type error | active |
| head-within-groups | Head within groups | `arrange(month, id) \|> slice_head(n = 1, by = patient)` | the first row of each patient, in the order of the table | active |
| lag-ordered-within-groups | Lag ordered within groups | local `order_by = month` with unique `(patient, month)` and `by = patient` | `lag` computed within each group, results in the original rows | active |
| lag-over-tied-rows | Lag over tied rows | `arrange(month)` with tied months, then `lag` | `unordered-slice` when the data is checked | active |
| lag-total-order | Lag over a total order | `arrange(month, id)` with unique `id`, then `lag` | `lag` follows the sorted rows | active |
| lag-unordered-table | Lag on an unordered table | `lag(value)` with no `arrange` and no `order_by` | `unordered-slice` | active |
| lag-within-entry-groups | Lag within entry groups | `mutate(patient := id, previous := lag(value, order_by = month), by = patient)` with unique `id` and tied months | `unordered-slice`: ties are judged in the groups as of entry, so the new unique `patient` does not hide them | active |
| order-survives-dropping-sort-column | Order survives removing its sort column | `assert_key(a) \|> arrange(a) \|> select(d) \|> slice_head(n = 2)` | accepted: the order was proved before `a` was removed | active |
| order-survives-filter-and-select | Order survives filter and select | filter after a total order, remove the sort column, then `lag` | the order still holds; nothing is sorted again | active |
| pull-column | Pull a column | `arrange(id) \|> pull(score)` and `pull(name)` | vectors in the table's order; the elements of an optional column are optional | active |
| pull-order-with-ties | Pull from a sorted table with ties | `arrange(month) \|> pull(id)` where two rows share `month` | `unordered-slice` when the program runs | active |
| pull-quoted-column | Pull a quoted column | ``pull(`Department ID`)`` | the column's values | active |
| pull-result-in-expression | Use a pulled column | `sum(t \|> filter(id > 1) \|> arrange(id) \|> pull(size))` in a helper, and the same on no rows | the sum; `[]` when there are no rows | active |
| pull-unknown-column | Pull a column that is not there | `pull(age)` on a table without `age` | `unknown-column` | active |
| pull-unordered-table | Pull from an unordered table | `pull(name)` on a table that was never arranged | `unordered-slice` | active |
| sample-by-group | Sample within groups | `slice_sample(n = 2, by = ward, seed = 1)` for wards of 3 and 1 rows | 2 different rows and 1 row: a group with fewer rows gives all of them | active |
| sample-ignores-row-order | A sample does not depend on row order | the same rows in another order, sampled with the same seed | the same 3 rows | active |
| sample-in-helper | Sample in a helper | `draw(t, size, seed) := t \|> slice_sample(n = size, seed = seed)`, called with constants | 2 | active |
| sample-keeps-duplicates | Sample rows that repeat | `slice_sample(n = 3, seed = 1)` on 4 equal rows | 3 rows | active |
| sample-more-than-rows | Sample more rows than there are | `slice_sample(n = 9, seed = 1)` on 4 rows, and `n = 0` | every row once, and no rows | active |
| sample-needs-seed | Sample without a seed | `slice_sample(n = 2)` | `wrong-arguments`, which asks for `seed =` | active |
| sample-size-from-data | Sample size computed from data | `slice_sample(n = size, seed = 1)`, where `size` is computed from a table | `needs-constant` | active |
| sample-unordered | A sample has no order | `arrange(id) \|> slice_sample(n = 2, seed = 1) \|> slice_head(n = 1)` | `unordered-slice` | active |
| slice-by-group | Slice by group | `slice_max(month, n = 1, by = patient)` | the last visit of each patient, unordered | active |
| slice-drops-ties-at-cutoff | Slice with ties dropped, tie at the cutoff | `slice_min(score, n = 2, ties = drop)` with scores `[1, 2, 2]` | `unordered-slice`: which tied row to keep is not decided | active |
| slice-drops-ties-inside | Slice with ties dropped, tie inside | `slice_min(score, n = 2, ties = drop)` with scores `[1, 1, 2]` | accepted: the tie does not cross the cutoff | active |
| slice-keeps-missing | Slice on missing values, kept | `slice_min(value, n = 5, missing = keep)` with one missing value | missing values come last | active |
| slice-keeps-ties | Slice keeps ties by default | `slice_max(score, n = 1)` with scores `[1, 2, 2]` | both rows tied at the cutoff | active |
| slice-missing-needs-policy | Slice on missing values without a policy | `slice_min(value, n = 1)` over a column that can be missing | `missing-policy-required` | active |
| slice-skips-missing | Slice on missing values, skipped | `slice_max(value, n = 5, missing = skip)` with one missing value | the row with a missing value is left out | active |
| slice-text-descending | Slice by text, descending | `slice_max(name, n = 2)` over mixed case text | byte order in every dialect | active |
| slice-tie-breaker | Slice with a tie-breaker | `slice_min(score, n = 2, ties = drop, order_by = desc(id))` with scores `[1, 2, 2]` | `order_by` decides between the tied rows | active |
| sort-then-head | Sort then take the head | `arrange(desc(v), id) \|> slice_head(n = 5)` with unique `id` | five largest, ties by `id` | active |
| sorted-head-with-ties | Head of a sorted table with ties | `arrange(d) \|> slice_head(n = 1)` where two rows share `d` | `unordered-slice` when the data is checked | active |
| sorted-head-without-ties | Head of a sorted table without ties | `arrange(a) \|> slice_head(n = 2)` where nothing proves `a` unique | accepted: the session checks the data and finds no ties | active |
| sorted-output-with-ties | Sorted output with ties | `arrange(d)` where two rows share `d` | sorted by `d`; tied rows compare as a set | active |
| text-order-by-bytes | String order is byte order | `arrange(name)` on mixed-case strings | byte order | active |

## Standard library

### [Reductions](stdlib.md#reductions)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| constant-column-by-group | Constant columns by group | `mean(x)`, `var(x)` and `sd(x)` by group, with three copies of `0.1` in one group and six of `0.7` in another | the repeated value, `0.0` and `0.0` for each constant group | active |
| constant-column-by-policy | Constant columns under each missing policy | `var(x)` and `sd(x)` under `skip` and `keep`, for a constant group with a missing value, a group with only missing values, one row, a constant group and an empty table | `0.0` for constant groups with two present values, `None` otherwise and for a missing value under `keep` | active |
| constant-column-whole-table | Constant column of a whole table | `mean(x)`, `var(x)` and `sd(x)` over a table that holds only `0.1` three times, and one that holds only `0.7` six times | `0.1`, `0.0` and `0.0`; `0.7`, `0.0` and `0.0` | active |
| constant-column-with-missing | Constant column with missing values | `mean(x)` and `sd(x)` by group, with `0.1` three times and a missing value in one group and `0.7` six times and a missing value in another, under `skip` and `keep` | the repeated value and `0.0` under `skip`, `None` under `keep` | active |
| count-and-proportion | Count and proportion of a condition | `summarize(count := sum(cost > 0.0), proportion := mean(cost > 0.0), missing = skip)` | `Int` count and `Float` proportion of `TRUE` | active |
| distinct-count-with-missing | Distinct count with missing values | `n_distinct([1, 2, None, None])` under `keep` and `skip` | 3 and 2, both `Int` | active |
| first-and-last-with-missing | First and last with missing values | `first`/`last` of `[None, 10, 20]` and `[10, 20, None]` under `keep` and `skip` | first: `None`/10 under keep, 10/10 under skip; last: 20/`None` under keep, 20/20 under skip | active |
| mean-overflow-by-group | Overflow of a mean by group | `mean(x)` by group over `1e308` three times | arithmetic-overflow: the sum is not finite, though every value is | active |
| mean-overflow-in-expression | Overflow of a mean inside a larger expression | `1.0 + mean(x) / 1e300` in a window over `1e308` three times | arithmetic-overflow: the sum is not finite, though the result would be | active |
| min-max-dates-and-text | min and max of dates and text | `min` and `max` over a `String` column and dates, by group | text compares by code point, so `Zed` comes before `ann`; dates compare in calendar order; a group with no present value gives `None` | active |
| spread-of-extreme-integers | Spread of extreme integers | `sd(n)` and `var(n)` by group, at both ends of the Int range, for equal values at the top of it, and for three values two apart | the spread to six digits, exactly `0.0` for the equal values | active |
| statistic-from-other-statistics | A statistic defined from others | `mad([1.0, 2.0, 4.0])`, rounded | `1.48`, the scaled median absolute deviation; no compiler rule names `mad` | active |
| sum-all-missing-group | Sum of an all-missing group | `summarize(s := sum(x), missing = skip)` on an all-missing group | `None : Float?` | active |
| sums-empty-and-missing-vectors | Sums of empty and missing vectors | `empty: [Int] := []; sum(empty)`; `sum([None,None], missing = skip)` with Int? elements; `sum([0,0])` | None, None, 0; nonempty known-present sum is present | active |

### [Transforms](stdlib.md#transforms)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| constant-column-in-expressions | Constant column inside larger expressions | the spread of a constant column inside a sum, `center(x)`, `scale(x)` and two helpers that use `mean(x)` and `sd(x)`, by group and over a whole table | `0.0` from `var` and `center`, `1.0` from the sum, and `None` from every division by the spread | active |
| constant-column-prefix-means | Prefix means of constant columns | `cummean(x, order_by = o)` by group over `0.1` six times and `0.7` six times, each stored out of order and starting with a missing value, under `skip` and `keep`, and `cummean(o)` in one group | the repeated value at every present row under `skip`, `None` at the missing row, and `None` throughout under `keep` | active |
| constant-column-standardized | Standardize a constant column by group | `scale(x)` and `standardize(x)` by group, with three copies of `0.1` in one group and six of `0.7` in another | `None` for every row of the constant groups | active |
| constant-table-standardized | Standardize a constant table | `scale(x)` and `standardize(x)` over a table that holds only `0.1` three times, and one that holds only `0.7` six times | `None` for every row | active |
| constant-vector-standardized | Standardize a constant vector | `standardize` and `scale` of `0.1` three times and of `0.7` six times, as vectors | no element has a value | active |
| cumulative-int-sum-overflow | A cumulative sum of Int is checked | `cumsum(x, order_by = id)` past the largest Int | `arithmetic-overflow` | active |
| cumulative-mean-within-groups | Cumulative mean within groups | `cummean(y, order_by = desc(o))` with `by = g` | each group averages from its own last row back, in the original rows | active |
| cumulative-overflow-after-missing | A cumulative overflow after a kept missing value | `cumsum(x, order_by = id, missing = keep)` where the first `x` is missing and the later ones add up past the range, for `Int` and `Float` | `None` in every row: no result adds the values after the missing one | active |
| cumulative-sum-missing-policy | Cumulative sums under a missing policy | `cumsum(x, order_by = id)` under `skip` and `keep` where one `x` is missing | skip continues past the gap, keep stays missing from it on | active |
| cumulative-sum-needs-order | A cumulative sum needs an order | `cumsum(x)` on rows with no order | `unordered-slice` | active |
| cumulative-total-of-no-rows | A grouped running total of no rows | `mutate(total := cumsum(count, order_by = [count, desc(group), id]), by = group)` after a filter that keeps no row | a table with no rows | active |
| lag-by-optional-column | Lag ordered by a column that can be missing | `lag(id, order_by = value)` where one `value` is missing | the row with a missing `value` comes last | active |
| lag-in-expression | Lag inside an expression | `value - lag(value, order_by = month)` per patient, and `lag` in a `filter` | the change since the previous row; `None` for the first | active |
| lag-in-helper-over-vector | A helper that lags a vector | `change(x) := x - lag(x)` on `[1, 4, 9]` | `[None, 3, 5]` | active |
| lag-in-helper | Lag in a helper | `change(x, when) := x - lag(x, order_by = when)` used per patient | the helper reads its columns in the given order | active |
| lag-of-empty-vector | Lag and lead of an empty vector | `lag` and `lead` of a vector with no values | an empty vector | active |
| lag-of-lag | Lag of a lag | `lag(lag(id, order_by = month), order_by = month)` per patient | the id two rows earlier; `None` for the first two | active |
| lag-of-vector-default | Lag and lead of a vector with a default | `lag([1, 2, 3], default = 0)` and other defaults | the default fills only positions outside the vector | active |
| lag-of-vector-missing | Lag and lead of a vector with missing values | `lag([1, None, 3])`, and with `default = 0` | missing values keep their place in the order and are not filled | active |
| lag-of-vector-named-offset | Lag of a vector by a named constant | `lag(xs, n = none)` and `lag(xs, n = two)`, where `none := 0` and `two := 2` | the names stand for 0 and 2 | active |
| lag-of-vector | Lag and lead of a vector | `lag` and `lead` of `[1, 2, 3]`, with `n` of 0, 1 and past the end | shifted by the vector's own order, with `None` where nothing is left | active |
| lead-offset-and-default | Lead, offset and default | `lead(value, n = 2, default = 0, order_by = desc(month))` per patient | descending order; rows past the end take the default, missing values stay missing | active |
| percent-rank-missing-policy | Percent rank under a missing policy | `percent_rank(x, missing = skip)` and `missing = keep` where one `x` is missing | skip ranks and counts the present rows, keep leaves the whole column missing | active |
| percent-rank-ties | Percent rank with ties and a singleton group | `percent_rank(x)` by group, where one group has tied values and another has one row | ties share the lowest rank, from 0 to 1; `None` in the group of one | active |
| percent-rank-vector | Percent rank of a vector | `percent_rank([30, 10, 20])` and `percent_rank([5])` | positions in input order; `None` for a single value | active |
| prefix-mean-of-opposite-extremes | Prefix mean of opposite extremes | `cummean(x, order_by = o)` over `1e308` and `-1e308` | `1e308` and `0.0`: no prefix overflows | active |
| prefix-mean-overflow | Overflow of a prefix mean | `cummean(x, order_by = o)` over `1e308` twice and `-1e308` | arithmetic-overflow: the second prefix adds up to more than a Float holds, though its mean would not | active |
| rank-text-by-bytes | Rank text by its bytes | `rank(s)` on `["b", "B", "é", "a"]` | uppercase first, accented letters last | active |
| rank-tie-methods | Rank with each way to break ties | `rank(x)` with `ties = average`, `min`, `max` and `dense` on `[3, 1, 3, 7]` | average is Float, the rest are Int | active |
| rank-under-missing-policy | Rank under a missing policy | `rank(x, missing = skip)` and `missing = keep` where one `x` is missing | skip ranks the present rows, keep leaves the whole column missing | active |
| row-numbers | Row numbers | `row_number(order_by = [month, desc(id)])` over the table and `row_number(order_by = month)` per patient | positions from 1 in the given order | active |
| standardize-missing-values | Standardize with missing values | `standardize([2.0,None,4.0], missing = skip)` | `[-0.70710678,None,0.70710678]` | active |
| standardize-reads-whole-column | Standardize reads the whole column | `standardize(revenue)` | whole-column; `Float?` | active |
| vector-mean-overflow-after-missing | A vector prefix mean overflows after a kept missing item | `cummean([None, 1e308, 1e308], missing = keep)` | `None` for every item: no result adds the items after the missing one | active |
| vector-overflow-after-missing | A vector prefix sum overflows after a kept missing item | `cumsum([None, 9007199254740991, 1], missing = keep)` | `None` for every item: no result adds the items after the missing one | active |
| vector-prefix-means | Running means use vector order | Average successive prefixes of an integer vector | Each result is a Float | active |
| vector-prefix-sums | Running sums preserve missing positions in vectors | Sum a vector with a gap | The accumulator resumes after the gap | active |
| vector-rank-missing-error | Rank rejects a missing vector element under error | Rank a vector containing None with missing = error | The missing element stops the run | active |
| vector-rank-ties | Tie methods rank a vector | `rank` of a vector with `ties = min` and `dense`, of text, and with a missing item under `keep` | the ranks a column gets, with no table in the program | active |
| vector-ranks | Ranks share ties in a vector | Rank three observations with a tie | Tied values receive their average rank | active |
| vector-sum-overflow | A vector prefix sum checks integer overflow | Accumulate past the largest Int | The checked sum fails | active |

### [Numbers](stdlib.md#numbers)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| parallel-min-and-max | Parallel minimum and maximum | `mutate(lo := pmin(a, b), hi := pmax(a, b))` with `b : Int?` | element-wise and lifted over presence: missing where `b` is missing, with no missing policy | active |
| powers-and-their-domain | Powers and their domain | `2 ^ (-3)`, `(-2) ^ 3.0`, `0 ^ 0`, `(-2) ^ 0.5`, `0 ^ (-1)` | `0.125`, `-8.0`, `1.0`, domain type error, domain type error | active |
| round-to-even | Rounding, truncating and the sign | `round`, `trunc` and `sign` on ties, negative and zero values | a tie goes to the even neighbour, `trunc` goes toward zero, and `sign` is an Int | active |
| rounding-column-to-digits | Rounding a column to digits | `mutate(x := round(x / 3, 2))` over a column | each value rounded to two decimals on every dialect | active |
| rounding-half-to-even | Rounding half to even | `round(2.5)`, `round(-0.5)` | `2.0`, `-0.0` | active |
| safe-helpers-require-nothing | Safe helpers have no requirement | `fine(x) := ratio(1.0, x)`; `fine(0.0)` | safe helpers have no domain requirement: `None` | active |
| safe-ratio-and-positive | Safe ratio and positive | `mutate(r := ratio(y, x), p := positive(x))` | `ratio` is `None` for a zero divisor and `positive` for a nonpositive value; `p in 1..` | active |

### [Parsing](stdlib.md#parsing)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| as-enum-column | An enum column from stored values | `as_enum` and `as_enum_or_none` on String and Int columns | enum columns; unknown values are `None` on request | active |
| as-enum-needs-enum | as_enum needs an enum | `as_enum("1", Int)` | `type-mismatch` | active |
| as-enum-stored-types | Enums stored as Float and Bool | `as_enum` on Float and Bool columns, and in a definition | the declared stored value gives its constructor | active |
| as-enum-unknown-constant | A constant that no level stores | `as_enum("Huge", Size)` | `parse-failure` statically, on every target | active |
| as-enum-unknown-value | Unknown value given to as_enum | `as_enum(name, Size)` where a row holds `tiny` | `parse-failure` in the session | active |
| as-enum | Enums from stored values | `as_enum(x, E)` on stored values, and `as_enum_or_none` | the stored value gives its constructor; an unknown value is an error, or `None` on request | active |
| date-parsing | Date parsing | `parse_date("04/07/2026", "DD/MM/YYYY")`, `parse_date_or_none("2026-07-04x", "YYYY-MM-DD")` | `d"2026-07-04"`, `None` | active |
| invalid-constant-date | Text that is not a date is a static error | `parse_date("2026-02-30", "YYYY-MM-DD")` | `parse-failure` statically, on every target | active |
| invalid-constant-number | Invalid constant number text | `parse_int("12.5")` | parse-failure statically | active |
| invalid-number-in-column | Invalid number text in a column | `parse_int(whole_text)` where a row holds `x` | parse-failure when the session evaluates it | active |
| number-and-bool-parsers | Number and Bool parsers | `parse_int`, `parse_float` and `parse_bool` on constants, and their `_or_none` aliases on text that does not parse | the values; `None` for a fraction, a space, a value outside the Int range, an infinite value and lowercase `true` | active |
| parse-number-columns | Parsing number and Bool columns | the `_or_none` parsers over text columns with invalid text and a missing value | invalid text and missing text are both missing in the result | active |
| parse-or-none | Invalid text becomes None only on request | `parse_date(x, "YYYY-MM-DD", invalid = none)` and `parse_date_or_none(x, "YYYY-MM-DD")` over valid and invalid text, one handled with `match` | the date where the text is valid, and `None` or the fallback where it is not | active |
| valid-numbers-in-column | Valid number text in a column | `parse_int`, `parse_float` and `parse_bool` over rows that all parse | the values, and missing text stays missing | active |

### [Missing values](stdlib.md#missing-values)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| coalesce-operator | Coalesce operator | `income ?? income2 ?? 0.0` with `income2` failing where `income` is present | no failure; result `Float`; `revenue ?? 0.0 > 1.0` parses as `(revenue ?? 0.0) > 1.0` | active |
| coalesce-removes-missingness | Coalesce removes missingness | `mutate(s := coalesce(cost, 0.0))` | `s : Float` | active |

### [Strings](stdlib.md#strings)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| characters-of-a-string | The characters of a String | `characters("né€😀")`; `characters("")` | one String for each Unicode code point; an empty vector | active |
| literal-prefix-and-suffix | Literal prefix and suffix | `filter(str_starts(name, ".") or str_ends(name, "."))` | the prefix and suffix are literal text, not patterns: only `.hidden` and `end.` match | active |
| string-ends-and-spaces | The start, the end and the spaces of a String | `str_starts`, `str_ends` and `str_trim` on empty, shorter and equal Strings | every String starts and ends with `""`; none starts or ends with a longer one; only the outer spaces go | active |
| unicode-case-mapping-and-trimming | Unicode case mapping and trimming | `str_to_upper`, `str_to_lower` and `str_trim` on non-ASCII text | full Unicode case mapping, with final sigma, and trimming of Unicode white space only | active |

### [Regex](stdlib.md#regex)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| end-anchor | End anchor is the end of the string | `[str_detect("a\n", r"a$"), str_detect("\n", r"^$"), str_detect("a", r"a$")]` | `[FALSE, FALSE, TRUE]`: `$` does not match before a final newline | active |
| pattern-checked-statically | Pattern validated statically | `filter(str_detect(region, r"(?=N)"))` | `syntax-error` before anything runs: lookaround is not in the regex dialect | active |
| plain-string-is-exact | A plain string matches exactly that text | `str_detect("3x5", "3.5")` and other text with regex punctuation | `"..."` is plain text and `r"..."` is a pattern | active |
| plain-text-in-matches | Plain text in matches() | `select(matches("a.b"))` over columns `a.b` and `axb` | only the column whose name holds exactly that text | active |
| regex-dialect-across-targets | Regex dialect on every target | `mutate(digit := str_detect(code, r"^\d$"), one := str_detect(code, r"^.$"))` | `\d` is the ASCII digits and `.` one code point on every target: `٣` is not a digit, `é` is one character | active |
| regex-name-in-str-detect | Regex bound to a name in str_detect | `digits := r"^\d+$"`, then `str_detect("2026", digits)` and `str_detect("20x6", digits)` | `(TRUE, FALSE)`: the name stands for its pattern | active |

### [Dates and times](stdlib.md#dates-and-times)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| calendar-arithmetic | Calendar arithmetic | `d"2024-02-29" + years(1)`, `d"2026-03-31" - months(1)`, `d"2026-03-01" - days(1)` | `d"2025-02-28"`, `d"2026-02-28"`, `d"2026-02-28"` | active |
| calendar-year-boundaries | The parts of a Date at the ends of years and months | `year`, `month` and `day` at the first and last dates, and around leap days | the calendar's own parts | active |
| conditional-between-dates | Conditional between dates | `mutate(due := if (flag) d"2009-11-13" else d"2027-01-23")` | a conditional between Date values: `due : Date`, chosen row by row | active |
| date-column-missing-values | Date column with missing values | date column with a missing value: `mutate(later := when + months(1), gap := when - d"2026-01-01")` | per-row clamped dates and day counts; missing stays `None` | active |
| date-differences-and-comparison | Date differences and comparison | `d"2026-03-10" - d"2026-01-01"`; `d"2026-01-01" < d"2026-02-01"` | `68`; `TRUE` | active |
| date-format-checked-statically | Date format checked statically | `parse_date("Jan 2026", "MMM YYYY")`, `"dd/mm/yyyy"`, a format without `DD`, or a format that is not a literal | `wrong-arguments`: a date format names `YYYY`, `MM` and `DD` once each and is written as a string | active |
| date-format-literal-characters | Date format with literal characters | `parse_date("2026%07%04", "YYYY%MM%DD")`, `parse_date_or_none("2026-02-30", "YYYY-MM-DD")` | `d"2026-07-04"`, `None`: characters other than the fields match themselves, and impossible dates are `None` | active |
| date-year-range | Dates outside years 0001 to 9999 are capability errors | `d"9999-12-31" + days(1)` | `dialect-capability`: dates run from 0001-01-01 to 9999-12-31 | active |
| month-arithmetic-clamps | Month arithmetic clamps | `d"2026-01-31" + months(1)` | `d"2026-02-28"` | active |
| months-from-empty-column | Months from a column in an empty table | `mutate(due := d"2024-02-29" + years(id))` on a table with no rows | a table with no rows | active |
| weekday-yearday-week-floor | Weekday, day of year and week floor | `wday`, `yday`, `floor_date(_, "week")` of `d"2026-01-01"` | `4`, `1`, `d"2025-12-29"` | active |

### [Vectors](stdlib.md#vectors)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| constant-vector-prefix-means | Prefix means of constant vectors | `cummean` of `0.1` three times, and of `0.7` six times with a missing item under `skip` | the repeated value for every present item | active |
| first-of-nested-values | first, last and coalesce of vectors in a vector | `first([[1], [2, 3]])`, `last([[1], [2, 3]])`, `coalesce([[1], [2]], [[3], [4]])` | `[1]`, `[2, 3]` and `[[1], [2]]`; `first` of no vectors is `None` | active |
| map-and-reduce | Map and reduce | `map([1,2,3], fn(x) x * 2)`; `reduce([1,2,3],0,fn(a,x) a+x)` | `[2,4,6]`; 6; ordinary host higher-order lowering permitted | active |
| rev-and-unique-keep-missing | rev and unique keep missing values | `rev(["a", None])`; `unique(["a", None, "a", None, "b"])` | `[None, "a"]`; `["a", None, "b"]`: `None` is one value among the others | active |
| unique-of-nested-values | unique and n_distinct of vectors, records and tuples | `unique([[1], [1], [2]])`; `n_distinct([{a = 1}, {a = 1}])` | `[[1], [2]]` and `1`: values are compared whole, whatever they hold | active |

## Contracts

### [Physical and nominal types](contracts.md#physical-and-nominal-types)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| contract-entity-keys | Contract entity keys | contracted entity keys patients.id and hospitals.id; visits.patient_id foreign key to patients | patient and hospital nominal domains incompatible; visits key shares patient domain | pending |
| enums-two-contracts | Enums from two contracts | two contract enums with equal labels; explicit shared enum annotation | independent domains initially incompatible; shared validated declaration permits combination | pending |

### [Validation](contracts.md#validation)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| contract-range-not-enforced | Contract range is not enforced | `range: [0, 100]` with a value of 101 | no failure | pending |
| failure-fraction-per-check | Each check has its own failure fraction | `validate(id > 1, id > 2, stop_above = 0.4)` on ids 1 to 4 | `validation-failed` for `id > 2` alone | active |
| optional-check-needs-policy | A check that can be missing needs a policy | `validate(ok)` where `ok` is a `Bool?` | `optional-condition` | active |
| required-contract-column-missing | Missing value in a required contract column | contracted source with `None` in a required column | validation fails before output | pending |
| required-contract-column-nan | NaN in a required contract column | required contracted float with NaN; conditional assertion `not active or population > 0` | requiredness fails after normalisation; no unconditional positive refinement | pending |
| unknown-row-under-error | An unknown row fails before the thresholds under error | `validate(ok, missing = error, stop_above = 0)` where two rows are missing | `missing-under-error` | active |
| unknown-row-under-keep | An unknown row leaves the fraction undefined under keep | `validate(ok, missing = keep, stop_above = 0)` where two rows are missing | the rows pass through and no threshold applies | active |
| validation-fractions | Validation fractions with missing predicates | validate predicates `[TRUE,FALSE,None,None]`, `[None,None]`, empty under skip | counts 1/1/2 and fraction 0.5; all unknown and empty yield undefined fraction, thresholds not applied | active |

## Dialects

### [Dialect modules](dialects.md#dialect-modules)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| bindings-named-like-builtins | Bindings named like host builtins | `float := 2.0; sum := 3.0; filter := 1.0; mean([1.0, 2.0]) + float + sum + filter` | `7.5` on every target: a binding never shadows a name the generated code relies on | active |

### [Lowering](dialects.md#lowering)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| match-lifted-over-column | Match lifted over a column | user function with `match` lifted over a column | native code, no callback | active |

### [Checks and adapters](dialects.md#checks-and-adapters)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| lock-leaves-floating-sum-unproved | Lock does not prove a floating sum | `1.0 / sum([1e16, 1.0, -1e16])` under a lock that observed a nonzero sum | the divisor check remains in generated code | pending |

### [Strict mode](dialects.md#strict-mode)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| inferred-schema-strict-mode | Inferred CSV schema in strict mode | inferred CSV in strict REPL; strict standalone export | exploration succeeds; export needs explicit schema or explicit full-snapshot schema commitment | pending |
| random-obligation-after-preview | Random-dependent obligation after preview | random-dependent key or nonzero assertion after successful preview | no snapshot proof; the obligation is reported and blocks a strict export | pending |

### [Foreign imports](dialects.md#foreign-imports)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| foreign-declaration-strict-mode | Foreign declarations in strict mode | foreign declaration in strict mode; non-strict foreign return of incompatible representation | strict rejection; return-boundary error in non-strict mode | pending |

### [Target programs](dialects.md#target-programs)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| proved-obligations-emit-no-checks | Proved obligations emit no checks | a proved key, bounds, promotion or overflow obligation in deterministic locked analysis | no redundant assertion or lock verification in emitted analysis | pending |

## Tooling

### [REPL](tooling.md#repl)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| unfinished-stage-repl | Unfinished stage in the REPL | unfinished `mutate(z := fn(` | prefix checks and previews; unfinished stage never runs | pending |

### [Probes](tooling.md#probes)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| probe-unfinished-pipeline | Probe on an unfinished pipeline | probe on incomplete pipeline and restricted derived data | completed prefix completion; no unfinished execution, restricted values hidden | pending |

### [Diagnostics](tooling.md#diagnostics)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| unknown-helper-in-pipe | Unknown helper in a pipe | `t \|> make_key(trip)` where `make_key` is undefined | `unknown-name` for `make_key`, not for `trip` | active |

## Session

### [Language and dialect](session.md#language-and-dialect)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| changing-target-after-write | Changing target after a write | `:target python-polars` after a `write` in an R session | no rewrite of the file; R-specific evidence discarded; values re-established only on demand | pending |

### [Saving](session.md#saving)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| save-one-binding | Saving one binding | session explores several bindings, then saves `result` | saved source and exports contain only `result` and its dependencies | pending |
| save-session | Saving a session | `save` after defines, replacements and a removal | canonical `.rp` in dependency order that checks to the same schemas | pending |

### [Inspection taps](session.md#inspection-taps)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| taps-in-pipeline | Taps in a pipeline | pipeline with `!view()` and `!hist(revenue)` taps, then `:save` | taps run once in pipeline order, leave the value unchanged and are absent from saved source | pending |

### [Evidence and locking](session.md#evidence-and-locking)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| discovered-pivot-levels | Pivot levels discovered from data | discover pivot levels B,A in full exploration without explicit levels | provisional A,B schema; explicit lock commits; changed levels require relock and downstream check | active |
| inferred-source-schema | Inferred source schema | source schema discovery accepted by explicit lock | no manual schema declaration needed; inferred schema remains provisional before acceptance | pending |
| input-changes-during-analysis | Input changes during analysis | input changes between verification and reading during Rupam analysis | use the pinned snapshot or report a consistency error before export | pending |
| proofs-do-not-cross-snapshots | Proofs do not cross snapshots | unknown domain in a generic helper instantiated on two different snapshots | successful proof for first cannot justify second; second rechecks | pending |
| proofs-do-not-cross-targets | Proofs do not cross targets | R proves an obligation through floating reduction, Python not evaluated | R proof cannot discharge Python obligation | pending |

## Agents

### [Session model](agent-interface.md#session-model)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| forked-session | Forked session | `fork`, define in the fork, `context` on both | original session unchanged | pending |
| redefined-dependency | Redefined dependency | `define` an item, redefine a dependency | dependant reported stale; old revision still served to an open result handle | pending |

### [Effects](agent-interface.md#effects)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| undeclared-write-effect | Write without its effect | evaluate `write_csv` without passing its effect set | rejected; nothing written | pending |

### [Data exposure](agent-interface.md#data-exposure)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| derived-from-restricted-column | Values derived from a restricted column | restricted column renamed, copied, aggregated | derived restricted values omitted from viewer, diagnostics and output | pending |
| paging-restricted-column | Paging a restricted column | `page` of a table with a restricted column at `rows` exposure | column absent; omission reported | pending |
| restricted-column-stays-hidden | Restricted column stays hidden | restricted column | absent from previews, viewer, diagnostics, output | pending |

### [Diagnostics as data](agent-interface.md#diagnostics-as-data)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| missing-policy-over-protocol | Missing-policy decision over the protocol | `filter(cost > 0.0)` with optional `cost` through the session protocol | `optional-condition` with a decision whose options are `missing = skip` and `missing = keep`, each with its schema consequence | pending |
| unknown-column-fix | Unknown column fix | `select(body_mas)` | `unknown-column` with a fix to `body_mass` | active |

### [Holes](agent-interface.md#holes)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| hole-in-summary | Hole in a summary | `penguins \|> summarize(m := todo, by = species)` | checks; hole reports numeric type, group scope and candidates including `mean(body_mass)`; `run` and `compile` refuse | pending |

### [R idioms](agent-interface.md#r-idioms)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| british-spelling | British spelling | `summarise(n := n())` | parsed and formatted as `summarize(n := n())` | pending |
| r-idioms | R idioms | `mean(x, na.rm = TRUE)`; `t %>% filter(x > 1)`; `NA` | `r-na-rm` decision; `r-pipe` fix; `r-na` fix | pending |

## Projects

### [Locks](projects.md#locks)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| input-changed-after-validation | Input changed after validation | input changed after validation | Rupam refuses to compile or run under the stale lock; standalone code performs no verification; relock and recompile | pending |
| lock-invalidation | What invalidates a lock | change input data, contract, dependency or compiler fingerprint; edit program text without changing lock requirements | Rupam rejects the changed lock fingerprint; text-only edits keep the lock; the old manifest retains its original fingerprints | pending |

## Guarantees

### [Control flow](guarantees.md#control-flow)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| cumulative-overflow-behind-condition | A cumulative overflow at rows a condition excludes | `if (used) cumsum(x, order_by = id) else 0` where the sum leaves the `Int` range only at a row with `used` FALSE | the running total of the selected row: only a selected row may fail | active |
| guarded-conversion | Guarded conversion | guarded whole conversion of `[None,2.0]`; inactive elements of a well-typed guarded branch | `[0,2]` for `if (some(x)) Int(round(x)) else 0`; no failure from inactive elements | active |
| inactive-branch-overflow | Overflow in an inactive branch | fully inactive conditional branch containing integer sum of `[MAX,1]` | no overflow; if any row selects branch, full-group sum runs and fails | active |
| nested-inactive-overflow | Overflow in a nested inactive branch | `if (a) (if (b) sum(x) else 0) else 1` where some row has `a` and another has `b`, but none has both, and `sum(x)` overflows | no overflow; a row demands the sum only when both conditions hold | active |
| reduction-inside-coalesce | Reduction inside coalesce | `mutate(r := coalesce(x, mean(y)), by = g)` | `mean(y)` is demanded only in groups with a missing `x`, over all of that group's `y` | active |
| reduction-inside-conditional | Reduction inside a conditional | `if (flag) mean(x) else 0.0` for group x `[2.0,4.0]`, flag `[TRUE,FALSE]` | `[3.0,0.0]`; full-group reduction, not selected subset | active |
| untaken-group-arm-overflow | An untaken group arm overflows | `match n() { 2 => 0, _ => sum(i) }` where the group of two rows would overflow | `[0, 7]`: only the group that takes the arm is checked | active |

### [Execution](guarantees.md#execution)

| ID | Case | Program | Expected | Status |
| --- | --- | --- | --- | --- |
| check-covers-stage-rows | Check covers every row of its stage | `mutate` that overflows `Int` in a row a later `filter` drops | arithmetic-overflow: a check covers every row of its stage, whatever later stages keep | active |
| compare-computed-numbers | Comparison of computed numbers in mutate | `mutate(low := 1.0 * -1.5 <= -2.5, big := customer_id * 2.0 > 2.0)` | Bool columns; only a Float result is checked to be finite | active |
| coverage-check-bound-join | Coverage check in a bound join | left join with an unmatched left row and `unmatched = error` bound as `j`, then `j \|> select(customer_id)` | join-keys: a coverage check in a bound table still runs when a later table reads it | active |
| filter-check-under-empty-join | Filter check under an empty join | `filter(..., missing = error)` on a missing condition, followed by `semi_join` with an empty table | missing-under-error: the filter's check runs even though the join's result is empty | active |
| key-check-bound-table | Key check in a bound table | `k := s \|> assert_key(id)` over ids `[1, 1, 2]`, then `k \|> select(v)` | not-a-key: a key check in a bound table still runs when a later table reads it | active |
| overflow-check-bound-table | Overflow check in a bound table | `a := s \|> mutate(y := x + x)` over `[MAX, 1, 1]`, then `a \|> select(g)` | arithmetic-overflow: a check in a bound table still runs when a later table reads it | active |
| pivot-check-before-join-check | Pivot check before join check | `pivot_wider` that produces a duplicate cell, followed by a join with `unmatched = error` | duplicate-pivot-cell: the pivot's check fails first, even though the join's coverage check reads the failed pivot | active |
| text-order-ignores-locale | Text order does not depend on the locale | `name < "a"` and `"B" <= "{b}"` over mixed case and punctuation | byte order in every dialect: upper case, then `_`, then lower case, then `{` | active |
