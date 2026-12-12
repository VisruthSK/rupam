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

## Required cases

| ID | Program | Expected |
| --- | --- | --- |
| C01 | `square(x) := x * x; square(3)` | `9 : Int` |
| C02 | `mutate(s := square(revenue))` | element-wise; `s : Float` |
| C03 | `mutate(s := square(cost))`, `cost : Float?` | `s : Float?` |
| C04 | `mutate(s := coalesce(cost, 0.0))` | `s : Float` |
| C05 | `mutate(a := revenue + 1.0, b := a * 2.0)` | `b` uses the new `a` |
| C06 | `mutate(revenue := revenue + 1.0)` | `revenue` replaced in place |
| C07 | `filter(cost > 0.0)` | type error naming `cost`; accepted with `missing = skip` |
| C08 | `select(region:cost)` | inclusive range in schema order |
| C09 | `select(typo)` | unknown column, with suggestions |
| C10 | `revenue := 3.0` then `mutate(a := revenue)` on a table with `revenue` | ambiguity error; `$revenue` and `^revenue` accepted |
| C11 | `standardize(revenue)` | whole-column; `Float?` |
| C12 | columns of two unrelated tables combined | type error |
| C13 | `summarize(s := sum(x), missing = skip)` on an all-missing group | `None : Float?` |
| C14 | `summarize(n := n())` on an empty table | one row, `n = 0`; with `by =`, zero rows |
| C15 | `left_join` with missing keys and unmatched rows | missing keys never match; right columns optional |
| C16 | join with a duplicated non-key column | type error |
| C17 | `distinct(x, missing = keep)` with several `None` | one `None` row; `n_distinct` counts it once |
| C18 | `arrange(desc(v), id) \|> slice_head(n = 5)` with unique `id` | five largest, ties by `id` |
| C19 | `slice_head(n = 5)` on an unordered table | type error |
| C20 | contracted source with `None` in a required column | validation fails before output |
| C21 | `range: [0, 100]` with a value of 101 | no failure |
| C22 | input changed after validation | Rupam refuses to compile or run under the stale lock; standalone code performs no verification; relock and recompile |
| C23 | restricted column | absent from previews, viewer, diagnostics, output |
| C24 | unfinished `mutate(z := fn(` | prefix checks and previews; unfinished stage never runs |
| C25 | `if (x > 0.0) log(x) else None` | type-checks; `log` receives only positive values |
| C26 | user function with `match` lifted over a column | native code, no callback |
| C27 | `mutate(rate := cases / population)` on unknown population; locked population containing zero or all nonzero | pending domain obligation; zero fails; all nonzero accepted on explicit lock; filter or ratio works without snapshot proof |
| C28 | source file with NaN in a float column | read as `None` |
| C29 | source file with infinity in a float column | read fails |
| C30 | `x == 0.3`, `x : Float`; `x ~= 0.3` | exact and approximate comparisons respectively; neither changes with binding extraction |
| C31 | `round(2.5)`, `round(-0.5)` | `2.0`, `-0.0` |
| C32 | `d"2026-01-31" + months(1)` | `d"2026-02-28"` |
| C33 | `DateTime<"UTC">` compared with `DateTime<"Europe/Paris">` | type error |
| C34 | `PatientId` joined against `HospitalId` | type error |
| C35 | `left_join` on a non-key without `relationship` | type error |
| C36 | `1..0`; `1..5 \|> rev()`; `1:3` outside a selector | empty vector; `[5, 4, 3, 2, 1]`; `r-range` with fix `1..3` |
| C37 | `[1, 2, 3] + [1, 2]` | type error: lifted vectors differ in length; no recycling |
| C38 | `arrange(name)` on mixed-case strings | byte order |
| C39 | `match bmi { ..<18.5 => Under, 18.5..<25.0 => Healthy, 25.0.. => Over }` on a column | enum column; exhaustive without `_` |
| C40 | `Int(x)` with `x : Float`; `Int(round(x))` | type error; accepted with checked range |

## Interaction and boundary cases

| ID | Program or input | Expected |
| --- | --- | --- |
| C41 | `inc(x) := x + 1; (inc(2), inc(2.5))` | `(3, 3.5) : (Int, Float)` |
| C42 | `100 * 0.75`; `[1, 2.5]`; `if (TRUE) 1 else 2.5` | `75.0`; `[1.0, 2.5]`; `1.0`, all float elements/results |
| C43 | `i := 9_007_199_254_740_991; i * 1.0` | `9007199254740991.0 : Float`; every Int promotes to Float exactly |
| C44 | maximum Int plus one; literal `9_007_199_254_740_992` | overflow; out-of-range literal error |
| C45 | `1e308 * 1e308` | arithmetic-overflow; never infinity or `None` |
| C46 | `x := 1e-200 * 1e-200; 1.0 / x` | x is zero; divisor refinement not established, type error |
| C47 | `exp(-1000.0)` | `0.0`, no positive refinement |
| C48 | `2 ^ (-3)`, `(-2) ^ 3.0`, `0 ^ 0`, `(-2) ^ 0.5`, `0 ^ (-1)` | `0.125`, `-8.0`, `1.0`, domain type error, domain type error |
| C49 | `Int(round(1e100))` | conversion-range error, not wrap or None |
| C50 | `1.0 ~= 1.000000001` in both operand orders; `0.0 == -0.0` | TRUE in both approximate comparisons; exact TRUE for zero |
| C51 | `x != 0` and `zero := 0.0; x != zero`, x is `1e-300` | both TRUE, nonzero refinement from exact comparison to known zero |
| C52 | `FALSE and None`, `TRUE or None`, `TRUE and None`, `FALSE or None`, `not None` with Bool? operands | FALSE, TRUE, None, None, None |
| C53 | `x == None`, `x != None`; `some(x)`, `none(x)` on `[1, None]` | comparisons rejected; predicates `[TRUE,FALSE]`, `[FALSE,TRUE]` |
| C54 | filter optional x `[None, -1, 2]` by `x > 0`, `skip` vs `keep` | skip retains `[2]` and present positive type; keep retains `[None,2]` and optional positive type |
| C55 | `if (some(x)) x + 1 else 0`, x is Int? | present Int; missing element becomes 0 |
| C56 | `empty: [Int] := []; sum(empty)`; `sum([None,None], missing = skip)` with Int? elements; `sum([0,0])` | None, None, 0; nonempty known-present sum is present |
| C57 | grouped mutate x `[2,9,4]`, key `[A,None,A]`, `m = mean(x), y = x + 1, missing = skip` | m `[3.0,None,3.0]`, y `[3,10,5]`; three rows |
| C58 | `standardize([2.0,None,4.0], missing = skip)` | `[-0.70710678,None,0.70710678]` |
| C59 | `avg(x) := mean(x)` then `summarize(m := avg(x), missing = skip)` for `[1,None,3]` | `2.0`; helper inherits policy |
| C60 | `mean_active(data, x)` filters active then reduces x; call with `revenue - cost`, rows as `(active, revenue, cost)` = `(TRUE,100,60),(FALSE,200,20),(TRUE,300,250)` | `45.0`, not `90.0` or a length error |
| C61 | helper replaces revenue with `revenue * 2` then averages substituted `revenue - cost`, initial `(100,60)` | `140.0`; removed referenced column gives a diagnostic |
| C62 | `center2(x) := x - mean(x); f(x) := mean(center2(x))` with x `[2.0,4.0]`, summarized with `missing = skip` | scalar `0.0`; nested reduction stays in group scope |
| C63 | mutate using an independently materialised vector of the same length, or two filtered table domains | reject positional attachment and cross-domain arithmetic |
| C64 | guarded whole conversion of `[None,2.0]`; inactive elements of a well-typed guarded branch | `[0,2]` for `if (some(x)) Int(round(x)) else 0`; no failure from inactive elements |
| C65 | required CustomerId joined to optional CustomerId with `missing = skip`; differing sign refinements | compatible keys; missing never matches; Int/Float key pair rejected |
| C66 | `relationship = one_to_one` with duplicate matching keys | cardinality error before output |
| C67 | left join with unmatched left order, `unmatched = error` | coverage error; unrelated unused right rows alone do not fail |
| C68 | full join left key `customer_id`, right key `id`, right-only required key 3 | coalesced key 3 in customer_id; unmatched non-key columns optional |
| C69 | replace key by constant, then join without relationship; rename key without replacing | first loses key, second preserves it |
| C70 | `distinct(id)` with rows `(1,40),(1,41)` | only id column, one row containing 1 |
| C71 | sort tied date then lag; sort by date and unique visit_id then lag | first fails totality obligation; second succeeds |
| C72 | local `order_by = date` with unique `(patient_id,date)` and `by = patient_id` | lag computed within each group, results realign to original rows |
| C73 | filter after total ordering, project away sort column, then lag | order witness preserved; no redundant sorting |
| C74 | `pivot_wider` duplicate id/level cell; explicit `values_fn = sum` | error without aggregation; sum with aggregation |
| C75 | enum-derived levels Height, Weight, only Height observed | both output columns in declared order; missing Weight cell optional |
| C76 | `pivot_longer` integer and float measurements | common Float with exact checked promotion |
| C77 | `across(starts_with("score_"), standardize)` | statically expanded columns; zero matches is a no-op; collisions rejected |
| C78 | row bind `{id:Int, x:Int}` with `{id:Int, y:Float}` | schema id:Int, x:Int?, y:Float?; missing cells added |
| C79 | `Table([{a = 1}, {a = 2.5}])` | table `{a:Float}`; unordered, no inferred uniqueness solely from construction |
| C80 | complete January and March cases to months `1..3` | February row created with None; fill changes only new cells by default |
| C81 | `expand` over known enum with an unobserved level and year `2025..2026` | complete Cartesian product, including unobserved level |
| C82 | required contracted float with NaN; conditional assertion `not active or population > 0` | requiredness fails after normalisation; no unconditional positive refinement |
| C83 | contracted entity keys patients.id and hospitals.id; visits.patient_id foreign key to patients | patient and hospital nominal domains incompatible; visits key shares patient domain |
| C84 | two contract enums with equal labels; explicit shared enum annotation | independent domains initially incompatible; shared validated declaration permits combination |
| C85 | restricted column renamed, copied, aggregated | derived restricted values omitted from viewer, diagnostics and output |
| C86 | malformed numeric CSV field; quoted empty text; unquoted empty field; large exact integer | schema error; present empty string; None; exact integer |
| C87 | `x := 1; f() := x; x := 2; f()` in script and REPL | 1; failed subsequent binding leaves session unchanged |
| C88 | inferred CSV in strict REPL; strict standalone export | exploration succeeds; export needs explicit schema or explicit full-snapshot schema commitment |
| C89 | change input data, contract, dependency or compiler fingerprint; edit program text without changing lock requirements | Rupam rejects the changed lock fingerprint; text-only edits keep the lock; the old manifest retains its original fingerprints |
| C90 | input changes between verification and reading during Rupam analysis | use the pinned snapshot or report a consistency error before export |
| C91 | `set_seed(0)` then random draws in strict mode | no warning; repeated same-target locked run reproduces draws; cross-target stream equality not required |
| C92 | `map([1,2,3], fn(x) x * 2)`; `reduce([1,2,3],0,fn(a,x) a+x)` | `[2,4,6]`; 6; ordinary host higher-order lowering permitted |
| C93 | `1_00_000`, `1.234_56`, `1e1_0`; `not x > 0`; `[..rest]` | valid literals, Boolean negation of comparison, valid rest-only pattern |
| C94 | source with unsupported formula or module import | unsupported-feature or parse error, not silent acceptance |
| C95 | nominal Usd used in `log` without explicit unwrapping | type error; explicit base conversion works with positive refinement |
| C96 | a proved key, bounds, promotion or overflow obligation in deterministic locked analysis | no redundant assertion or lock verification in emitted analysis |
| C98 | foreign declaration in strict mode; non-strict foreign return of incompatible representation | strict rejection; return-boundary error in non-strict mode |

| C99 | `zero := 0.0; x == zero` versus `x == 0.0`, including signed zero and tiny nonzero | identical exact results and refinements |
| C100 | `set missing = skip; avg(x) := mean(x)` called in a verb with `missing = keep`, x `[1,None,3]` | lexical skip yields 2.0; helper with no lexical policy inherits propagate and yields None |
| C101 | pass contextual `mean_by` through a higher-order forwarding helper | deferred expression, group scope and policy requirements preserved; a parameter used both as a single value and reduced rejected with `shape-conflict` |
| C102 | helper captures lexical `offset`; an earlier mutation adds column `offset` | captured reference remains lexical; explicit column reference sees added column; a genuinely ambiguous fresh name fails |
| C103 | `` mutate(`missing` := none(x), `by` := region, by = region) `` | output columns named missing and by; grouping uses input region; duplicate decoded output names rejected; formatter preserves required quotes |
| C104 | `summarize(m := mean(x), by = region, missing = skip, group_missing = keep)` with `(None,1),(None,None),(A,3)` | missing-region group retained with mean 1; A mean 3 |
| C105 | grouped mutate with required x, missing grouping key and `group_missing = skip` | group-dependent result optional and excluded row None; row count unchanged |
| C106 | `mutate(across(where(is_number), standardize), by = year)` | implicit selection excludes year; generated expressions read entry snapshot; later arguments see outputs |
| C107 | explicitly mutate grouping column then compute grouped mean | group membership fixed at verb entry |
| C108 | `slice_min(score, n = 2, ties = drop)` with scores `[1,1,2]` then with `[1,2,2]` | first succeeds with sorted tied output; second needs cutoff tie-breaker |
| C109 | validate predicates `[TRUE,FALSE,None,None]`, `[None,None]`, empty under skip | counts 1/1/2 and fraction 0.5; all unknown and empty yield undefined fraction, thresholds not applied |
| C110 | fully inactive conditional branch containing integer sum of `[MAX,1]` | no overflow; if any row selects branch, full-group sum runs and fails |
| C111 | integer sum `[MAX,1,-MAX]` and permutations | arithmetic-overflow in every order: the sum of magnitudes leaves the Int range |
| C112 | write/read required empty string and optional None to CSV | quoted empty string stays present; unquoted empty remains missing |
| C113 | select no columns from a three-row table | zero columns, three rows, n() = 3 |
| C114 | random-dependent key or nonzero assertion after successful preview | no snapshot proof; the obligation is reported and blocks a strict export |
| C115 | discover pivot levels B,A in full exploration without explicit levels | provisional A,B schema; explicit lock commits; changed levels require relock and downstream check |
| C116 | source schema discovery accepted by explicit lock | no manual schema declaration needed; inferred schema remains provisional before acceptance |
| C117 | R proves an obligation through floating reduction, Python not evaluated | R proof cannot discharge Python obligation |
| C118 | probe on incomplete pipeline and restricted derived data | completed prefix completion; no unfinished execution, restricted values hidden |
| C119 | `if (flag) mean(x) else 0.0` for group x `[2.0,4.0]`, flag `[TRUE,FALSE]` | `[3.0,0.0]`; full-group reduction, not selected subset |
| C120 | unknown domain in a generic helper instantiated on two different snapshots | successful proof for first cannot justify second; second rechecks |
| C121 | `mutate(group := id, previous := lag(value, order_by = month), by = group)` with unique `id` | `lag` is ordered within the entry groups; uniqueness of the new `group` does not discharge the ordering requirement |
| C122 | `1.0 / sum([1e16, 1.0, -1e16])` under a lock that observed a nonzero sum | the divisor check remains in generated code |
| C123 | `mutate(r := coalesce(x, mean(y)), by = g)` | `mean(y)` runs only in groups with a missing `x`, over all of that group's `y` |
| C124 | `center(x) := x - mean(x); apply(f, x) := f(x)` then `mutate(z := apply(center, value), by = group)` | same result as `mutate(z := value - mean(value), by = group)` |
| C125 | `map([1.234, 5.678], round(_, 2))` | `[1.23, 5.68]` |
| C126 | `lookup(customers, customer_id = 7)` on a key, then on a non-key | a `{...}?` row; type error |
| C127 | `match x, y { 0, _ => A, _, 0 => B, _, _ => C }` | exhaustive; selects per row |

## Agent and session cases

| ID | Program or input | Expected |
| --- | --- | --- |
| C128 | `penguins \|> summarize(m := todo, by = species)` | checks; hole reports numeric type, group scope and candidates including `mean(body_mass)`; `run` and `compile` refuse |
| C129 | `filter(cost > 0.0)` with optional `cost` through the session protocol | `optional-condition` with a decision whose options are `missing = skip` and `missing = keep`, each with its schema consequence |
| C130 | `select(body_mas)` | `unknown-column` with a fix to `body_mass` |
| C131 | `mean(x, na.rm = TRUE)`; `t %>% filter(x > 1)`; `NA` | `r-na-rm` decision; `r-pipe` fix; `r-na` fix |
| C132 | `define` an item, redefine a dependency | dependant reported stale; old revision still served to an open result handle |
| C133 | evaluate `write_csv` without passing its effect set | rejected; nothing written |
| C134 | `page` of a table with a restricted column at `rows` exposure | column absent; omission reported |
| C135 | `fork`, define in the fork, `context` on both | original session unchanged |
| C136 | `save` after defines, replacements and a removal | canonical `.rp` in dependency order that checks to the same schemas |
| C137 | helper annotated `(t: Table<{a: Int, b: String}>)` applied to a table whose columns are `b, a` | accepted; the result keeps the order `b, a` |

| C138 | `n_distinct([1, 2, None, None])` under `keep` and `skip` | 3 and 2, both `Int` |
| C139 | `first`/`last` of `[None, 10, 20]` and `[10, 20, None]` under `keep` and `skip` | first: `None`/10 under keep, 10/10 under skip; last: 20/`None` under keep, 20/20 under skip |
| C140 | `elevation` (four ranges over `[1, 3000]`) applied to a contract-bounded column, then to an unbounded one | first checks; second is `nonexhaustive-match` naming the uncovered intervals |
| C141 | `income ?? income2 ?? 0.0` with `income2` failing where `income` is present | no failure; result `Float`; `revenue ?? 0.0 > 1.0` parses as `(revenue ?? 0.0) > 1.0` |
| C142 | `x not in ys` and `not (x in ys)` over optional `x`, empty `ys` and `ys` containing `None` | identical results |
| C143 | `match? score { 90.. => "A", ..<90 => "B" }` over `[95, None, 10]` | `["A", None, "B"]`, type `String?` |
| C144 | `:target python-polars` after a `write` in an R session | no rewrite of the file; R-specific evidence discarded; values re-established only on demand |
| C145 | pipeline with `!view()` and `!hist(revenue)` taps, then `:save` | taps run once in pipeline order, leave the value unchanged and are absent from saved source |
| C146 | `0 < x <= 10` over `[0, 5, 10, 11]`; `1 < 2 > 0`; `1 == 1 == 1` | `[FALSE, TRUE, TRUE, FALSE]`; both others `syntax-error` |
| C147 | `p(x: Float in 0..1) := x`; `p(0.5)`, `p(1.5)`, `p(mean(probs))` where `probs` has contract bounds [0, 1] | 0.5; `refinement-required` naming (1, 1.5]; checks |
| C148 | `Float in 0<..<1` written as a parameter and displayed by `:type` | displayed as written |
| C149 | `as_enum(island)` over values Torgersen, Biscoe, Dream, `None` | enum levels Biscoe, Dream, Torgersen; `None` kept; provisional until `:lock` |
| C150 | `as_enum(x)` over 51 distinct values | enum of 51 levels with the `many-levels` warning |
| C151 | `summarise(n := n())` | parsed and formatted as `summarize(n := n())` |
| C152 | `d"2024-02-29" + years(1)`, `d"2026-03-31" - months(1)`, `d"2026-03-01" - days(1)` | `d"2025-02-28"`, `d"2026-02-28"`, `d"2026-02-28"` |
| C153 | `d"2026-03-10" - d"2026-01-01"`; `d"2026-01-01" < d"2026-02-01"` | `68`; `TRUE` |
| C154 | `wday`, `yday`, `floor_date(_, "week")` of `d"2026-01-01"` | `4`, `1`, `d"2025-12-29"` |
| C155 | `parse_date("04/07/2026", "%d/%m/%Y")`, `parse_date("2026-07-04x", "%Y-%m-%d")` | `d"2026-07-04"`, `None` |
| C156 | date column with a missing value: `mutate(later := when + months(1), gap := when - d"2026-01-01")` | per-row clamped dates and day counts; missing stays `None` |
| C157 | `summarize(count := sum(body_mass > 4000), proportion := mean(body_mass > 4000), missing = skip)` | `Int` count and `Float` proportion of `TRUE` |
| C158 | `match x { ..3500 => "small", 3500.. => "large" }` | `overlapping-patterns` naming `3500` |
| C159 | `match x { ..<3500 => "small", 3600.. => "large" }` | `nonexhaustive-match` naming the uncovered interval `3500..<3600` |
| C160 | `m := 3`, `f(x) := x * m`, then `f(2.5)` | `f : (Number) -> Number`; `7.5 : Float` |
| C161 | `f(x: Number) := x * 3`, then `f(2)` and `f(2.5)` | accepted; `6 : Int` and `7.5 : Float` |
| C162 | `center(x) := x - mean(x)` shown by `:type` | signature shows the column-shaped parameter and result |
| C163 | `t |> make_key(trip)` where `make_key` is undefined | `unknown-name` for `make_key`, not for `trip` |
| C164 | session explores several bindings, then saves `result` | saved source and exports contain only `result` and its dependencies |
| C165 | `square([1, 2, 3])`; `[1, 2] + [3, 4]` | `[1, 4, 9]`; `[4, 6]`: functions and operators lift over vectors |
| C166 | `Some([1, 2, 3])`; `[1, None]` | `[Int]?`; `[Int?]`: a whole vector or None, and a vector whose items may be None |
| C167 | `xs: [Int]? := None`; `ys: [Int]? := [1, 2]`; then `xs` | both accepted; `xs : [Int]?`, a vector or None |
| C168 | `rename(income := revenue)` | column renamed in place, values unchanged |
| C169 | `count(region)` | one row per region with its row count `n : Int` |
| C170 | `pivot_longer(cols = [x, y], names_to := k, values_to := v)` | one row per cell: the column name in `k`, its value in `v` |
| C171 | `pivot_wider(names_from = k, values_from = v, levels = [a, b])` with an absent cell | one row per id; the absent cell is `None` |
| C172 | `inner_join` with a missing key and unmatched rows | only matched rows; a missing key never matches |
| C173 | `right_join` with an unmatched right row | every right row kept; left columns optional |
| C174 | `full_join` with a missing key and unmatched rows on both sides | every row of both tables; the key coalesced; a missing key never matches |
| C175 | `semi_join` with a missing key | left rows with a match, left columns only |
| C176 | `anti_join` with a missing key | left rows without a match, including the row whose key is missing |
| C177 | `filter(x >= 1 and x <= 3) \|> mutate(r := 10 - x)` | bounds from the filter flow through arithmetic: `x in 1..3`, `r in 7..9` |
| C178 | `big(v) := v >= 2`; `filter(big(x))` | the helper's proposition refines `x` exactly as `filter(x >= 2)` does |
| C179 | `filter(x < y and y < 1000)` | relation and interval tighten each other: `x <= 998` |
| C180 | `filter(x + y <= 5 and y >= 2)` | a sum bound with a column bound gives `x <= 3` |
| C181 | `filter(x % 2 == 1) \|> mutate(q := 6 / x, next := x + 1, r := x % 2)` | odd `x` is nonzero, so the division needs no proof; `next` is even and `r` is 1 |
| C182 | `3.0 / 0.0` | `refinement-required`: the divisor is known to be 0 |
| C183 | `sqrt(-4.0)` | `refinement-required`: the operand is known to be negative |
| C184 | `log(0.0)` | `refinement-required`: the operand is known not to be positive |
| C185 | `(-8.0) ^ 0.5` | `refinement-required`: a negative base with a fractional exponent |
| C186 | `inverse(x) := { d := x - 1.0; 1.0 / d }`; `twice(y) := inverse(y + 1.0)`; `twice(0.0)` | the requirement reaches through the local binding and the outer helper to the call: `refinement-required` |
| C187 | `inverse(x) := 1.0 / x`; `inverse(4.0)` | a call inside the domain is accepted: `0.25` |
| C188 | `type Probability = Float in 0..1`; `p(x: Probability) := x`; `p(1.5)` | `refinement-required` naming the alias's interval |
| C189 | `match x { _ if x > 0.0 => log(x), _ => 0.0 }` called with `-1.0` | the guard protects its arm: `0.0` |
| C190 | `mutate(q := 8.0 / x)` over data whose `x` is not proved nonzero | a pending obligation over the snapshot, not a type error; values computed |
| C191 | `mutate(r := ratio(y, x), p := positive(x))` | `ratio` is `None` for a zero divisor and `positive` for a nonpositive value; `p in 1..` |
| C192 | `fine(x) := ratio(1.0, x)`; `fine(0.0)` | safe helpers have no domain requirement: `None` |
| C193 | `summarize(s := sqrt(-n()), by = x)` | `n()` is at least 1 in a group, so the operand is negative: `refinement-required` |
| C194 | `match v { ..<1.0 => 0.0, _ => log(v) }` called with `-3.0` | the arm after an unguarded half-line arm knows `v >= 1`, so `log` needs no proof: `0.0` |
| C195 | `match v { n => log(n) }` called with `-1.0` | the bound variable carries the subject's requirement to the call: `refinement-required` |
| C196 | `filter(x >= 0) \|> mutate(b := match x { 0..<2 => 1, 2.. => 2 })` | the known bound makes the range match exhaustive |
| C197 | `mutate(b := match x { 0..<2 => 1, 2.. => 2 })` with no bound on `x` | negative values are uncovered: `nonexhaustive-match` |
| C198 | `a := s \|> mutate(y := x + x)` over `[MAX, 1, 1]`, then `a \|> select(g)` | the bound table's check still runs: `arithmetic-overflow` |
| C199 | `k := s \|> assert_key(id)` over ids `[1, 1, 2]`, then `k \|> select(v)` | the bound table's key check still runs: `not-a-key` |
| C200 | `j := o \|> left_join(c, ..., unmatched = error)` with an unmatched left row, then `j \|> select(customer_id)` | the bound join's coverage check still runs: `join-keys` |
| C201 | `read_csv(..., schema = {id: Int, score: Int?})` where every `score` cell is empty | accepted; `score` holds only missing values |
| C202 | `read_csv(..., schema = {id: Int, when: Date})` on a header with no rows | accepted; an empty table of the declared schema |
| C203 | `mutate(customer_id := 1) \|> left_join(c, by = customer_id, ...)` against an `Int` key | accepted; the literal column is `Int` |
| C204 | `filter(str_starts(name, ".") or str_ends(name, "."))` | the prefix and suffix are literal text, not patterns |
| C205 | `mutate(due := if (flag) d"2009-11-13" else d"2027-01-23")` | `due : Date`, chosen row by row |
| C206 | `mutate(g := mean(a), by = c, missing = keep)` grouped by a column named `c` | each group's mean; missing where the group has a missing `a` |
| C207 | `mutate(lo := pmin(a, b), hi := pmax(a, b))` with `b : Int?` | element-wise: missing where `b` is missing |
| C208 | `pivot_wider(names_from = k, values_from = v, levels = [a, b])` where two rows share an id and a key | fails with `duplicate-pivot-cell` |
| C209 | `pivot_wider(names_from = k, values_from = v, levels = [a])` where a key is not a level | fails with `pivot-shape` |
| C210 | `filter(x > 0, missing = error)` with a missing `x` | fails with `missing-under-error` |
| C211 | `summarize(s := sum(x), missing = error)` with a missing `x` | fails with `missing-under-error` |
| C212 | `full_join(r, by = d, relationship = one_to_many)` where an unmatched left key repeats | accepted: the relationship constrains matching rows only |
| C213 | `left_join(r, by = d, relationship = many_to_one)` where a matched right key repeats | fails with `join-relationship` before output |
| C214 | a line that ends in a date literal, followed by another item | two items; the date literal ends the first |
| C215 | `str_to_upper`, `str_to_lower` and `str_trim` on non-ASCII text | full Unicode case mapping with final sigma; only Unicode white space is trimmed |
| C226 | `{ set missing = skip; sum(xs) }` with xs `[1, None, 3]` | the block's setting applies inside it: 4 |
| C227 | `sum(xs)` after a block containing `set missing = skip` | the setting expired at the closing brace: `missing-policy-required` |
| C228 | `totals(d) := { set missing = skip; d \|> summarize(t := sum(x)) }` | the helper keeps its body's policy wherever it is called |
| C229 | `type Customer = {...}` as `schema = Customer` and `Table<Customer>` | accepted; the alias means the record type it names |
| C230 | `type Keyed<K> = {customer_id: K, ...}` as `schema = Keyed<String>` | accepted; `customer_id` is read as `String` |
| C231 | `type Id = Int` as `schema = Id` | rejected: a schema is a record type, `wrong-arguments` |
| C232 | `summarize(m := { set missing = skip; mean(x) }, missing = error)` | the innermost lexical policy wins: skip, so 2.0 |
| C233 | `names(c: Table<{...}>) := c \|> select(name)` called on a read | the annotated parameter is the same table as an unannotated one, on every target |
| C234 | `total := { k := 0; fn(v) sum(v, missing = skip) + k }` on `[1, None, 3]` and `[1, 2]` | the binding is a helper over the block's bindings, which run once: 7 |
| C235 | `1..3`, `1<..3`, `1..<3`, `1<..<3` and the marked spellings `1=..=3`, `1=..3` | `[1, 2, 3]`, `[2, 3]`, `[1, 2]`, `[2]`; marked spellings are the same ranges |
| C236 | `type Negative = Float < 0`; `f(x: Negative) := x`; `f(1.0)` | `refinement-required`: `< 0` is `in ..<0` |
| C237 | `mutate(r = x + 1)` declares a column with `=` | `wrong-arguments` naming `:=` |
| C238 | `sub(a, b) := a - b`; `g := 10 |> sub(_, _)`; `g(3)` | `7`: the piped value fills the first hole and the call is a function of the rest |
| C239 | `a := 1; b := a + 1; b` on one line | `2`: `;` ends an item |
| C240 | trailing commas in parameters, arguments, tuples, lists, records and patterns | `(3, [1, 2], 3)` |
| C241 | `f(x: Float?) := x ?? 0.0` called with `1.0`, `Some(2.0)` and `None` | `(1.0, 2.0, 0.0)`: a present argument meets an optional parameter |
| C242 | `summarize(total := sum(revenue), count := n(), average := total / count, spread := max(revenue) - average, by = region)` | later summaries see earlier ones as group values: North 400.0, 2, 200.0, 100.0 |
| C243 | `summarize(revenue := mean(revenue), s := sum(revenue))` with an input column `revenue` | `ambiguous-name` |
| C244 | `summarize(revenue := mean(revenue), twice := ^revenue * 2.0, raw := sum($revenue))` | `^` is the earlier summary, `$` the input column: 162.5, 325.0, 650.0 |
| C245 | `mutate(by := region, missing := revenue * 2.0, top := max(revenue), by = region)` | columns `by` and `missing` declared without quoting; `by = region` still groups |
| C246 | helper `revenue(x) := x` and a column `revenue` used bare in `mutate` | `ambiguous-name`: any binding of the name makes it ambiguous |
| C247 | `select(ends_with("st"))` | the columns whose names end with `st`, in schema order |
| C248 | `select(contains("e"))` | the columns whose names contain `e`, in schema order |
| C249 | `select(matches(r"^c[a-z]+$"))` | the columns whose names match the regular expression, in schema order |

## Additional implementation requirements

The interaction cases above are normative acceptance criteria, not results of
executed tests. The typed-core inference rules described in Types must be
specified as a minimal calculus and tested before implementing the full
standard library. Add concrete fixtures for the supported parameter annotations,
constraint solving and generalisation, policy capture and call instantiation.
Include negative cases and confirm that a proof derived from one target or
snapshot is never reused for a different one without valid shared evidence.

### Live viewer interaction

Open a table and edit a Rupam filter without submitting it. Compare the full result and logical schema against the identical REPL expression and compiled script on the same snapshot. Leave a trailing pipe, misspell a column and correct it. Keep the previous grid labelled until the correction succeeds. Deliver a late reply and verify it cannot overwrite current rows or diagnostics. Verify an effectful draft performs no write, scrolling performs no evaluation, and saving the filter adds the binding to the accepted source. Exercise completion while typing in a real terminal and check that horizontal cursor movement preserves all columns that already fit.

## Benchmarks

The [Brown Benchmark for Table Types](https://github.com/brownplt/B2T2), with
coverage reported in [the B2T2 datasheet](../b2t2.md).
