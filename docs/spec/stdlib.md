# Standard library

Each name has one documented spelling. British spellings of function and verb
names (`summarise`, `normalise`, `colour`) are accepted silently and formatted
to the documented spelling; they never appear in completion, help or
diagnostics.

Functions lift per [Types](types.md). Table operations use native vectorised
lowerings or narrow adapters; the common supported core is available in both
dialects. Reductions take `missing =` for optional inputs. Ordinary vector
functions may use host higher-order operations. `T?` in the signatures below
is conservative: inference removes optionality when definedness is proved.

## Reductions

| Function | Result |
| --- | --- |
| `n()` | `Int`, row count of the table or group |
| `n_distinct(x)` | `Int`, `n(distinct(x))` under the same policy; see Missing values |
| `sum(x)` | `Int?` for integer or Boolean input, `Float?` for float input; `None` over no present values |
| `prod(x)` | `Float?`; `None` over no present values |
| `mean(x)`, `median(x)` | `Float?`; `None` over no present values |
| `var(x)`, `sd(x)` | `Float?`, sample statistics (divisor `n - 1`); `None` under two present values, and exactly `0.0` for equal values |
| `min(x)`, `max(x)` | `T?` for comparable `T`; `None` over no present values |
| `quantile(x, p, method = type7)` | `Float?`; R's quantile conventions |
| `mad(x)`, `iqr(x)` | `Float?`, robust spread |
| `any(x)`, `all(x)` | `Bool?` over Boolean input; see Missing values |
| `sum(b)`, `mean(b)` on `Bool` | count and proportion of `TRUE`, respectively |
| `first(x)`, `last(x)` | `T?`; total observation order or ordered vector required |

Numeric statistics use R conventions unless stated otherwise. Numeric
statistics accept numeric input; `sum` and `mean` also accept Bool. `min` and
`max` accept comparable input. Floating results use the numeric conversion rules.
Quantile `p` is a scalar in [0, 1]; `method = type1` through `type9` denote
R's nine quantile definitions, default type 7: interpolate the sorted values
at one-based position `1 + (n - 1) * p`. `iqr` is the type-7 upper quartile
minus the lower quartile. `mad` is `1.4826 * median(abs(x - median(x)))`;
`mad(x, constant = 1.0)` gives the unscaled MAD. Empty input is missing as
specified in [Missing values](missing.md), including for `sum` and `prod`.
An `Int` sum is exact. It fails with `arithmetic-overflow` when the sum of
the absolute values of its present operands leaves the Int range, so no
partial sum in any order leaves the range and native summation over doubles
or `Int64` is exact: `[MAX, 1, -MAX]` overflows in every order. Counts are
`Int`. For Float reductions use numerically stable host algorithms where
available; if an intermediate overflow can be avoided by a
semantics-preserving stable algorithm, prefer it. Nonfinite final results are
errors. Native floating rounding and algorithm limitations remain documented;
dynamic checks report a nonfinite intermediate result rather than accept a
wrong one, and fixtures must distinguish this limitation from integer
exactness. `first` and `last` are positional; `n_distinct` is `n(distinct(x))` (see
[Missing values](missing.md#results)). Exact relational equivalence, not
approximate numerical comparison, defines distinctness.

## Transforms

Return an aligned column or vector of the input's length. Under `by =` they
apply per group. Numeric transforms use Float output except integer
cumulative sums and integer-valued ranks; undefined results are optional.

| Function | Result |
| --- | --- |
| `center(x)` | `x - mean(x)` |
| `scale(x)` | `x / sd(x)` |
| `standardize(x)` | `(x - mean(x)) / sd(x)`; `method = robust` uses median and scaled MAD |
| `rescale(x)` | `(x - min(x)) / (max(x) - min(x))`; `to = [a, b]` maps to the range |
| `rank(x, ties = average)` | one-based rank by ascending value, with `average`, `min`, `max` or `dense` ties |
| `percent_rank(x)` | `(rank(x, ties = min) - 1) / (present_count - 1)`; `None` for a singleton |
| `ntile(x, n)` | one-based integer bucket; sorted ascending by x, ties broken by total observation order |
| `cumsum(x)`, `cummean(x)` | ordered prefixes |
| `lag(x, n = 1, default = None)`, `lead(x, n = 1, default = None)` | shift by positions; boundary fill |
| `row_number()` | one-based position of each row, an Int |

`scale`, `standardize` and `rescale` return `None` for every element when the
divisor is zero or undefined. `rescale` defaults to `(0.0, 1.0)` and permits
any finite endpoints. Average rank is Float; min/max/dense ranks are
Int. Dense ranks count distinct smaller values plus one. `ntile` requires a
positive Int bucket count; distribute observations into buckets differing
in size by at most one, larger buckets first. Distinct values establish the
rank order directly; only ties require meaningful observation order, not
arbitrary physical row positions. Positional transforms accept
operation-local `order_by =` for columns (see [Tables](tables.md#order)).
On vectors, `rank` returns ranks in input order, and `cumsum`, `cummean`, `lag`
and `lead` use the vector's own order.

For centering, scaling, ranking and rescaling, `skip` computes using present
observations, preserving missing positions; `keep` produces missing
results for the entire affected group. For cumulative operations, `skip`
returns `None` at missing positions and continues the accumulator; `keep`
returns `None` at and after the first missing value. `error` fails on missing
input. `cumsum` of Int is checked Int. `lag`/`lead` preserve missing
positions and shift by a nonnegative Int offset; they take no missing
policy because they do not drop or aggregate values. A compatible `default`
fills only positions outside the input. Output is optional if a missing
input or boundary can occur.

## Numbers

`abs`, `sign`, `sqrt`, `exp`, `log`, `log2`, `log10`, `floor`, `ceiling`,
`trunc`, `round(x, digits = 0, ties = even)`, `pmin(a, b)`, `pmax(a, b)`,
`clamp(x, lo, hi)`, `div`, `ratio`, `positive`, `nonnegative`, `nonzero`,
`is_approx(a, b, atol = 0.0, rtol = sqrt(eps(Float)))`.

`abs` preserves numeric type; `sign` returns Int (-1, 0, 1); transcendental
and rounding functions return Float. `div` returns Int. `pmin`, `pmax`
and `clamp` use a compatible common comparable type; `clamp` requires
`lo <= hi`. `min` and `max` reduce; `pmin` and `pmax` are element-wise.
Numeric domains, promotion, rounding and finite-result rules are in
[Types](types.md#numbers). `ratio` returns Float?; sign helpers return the
refined numeric type or `None`. Safe helpers handle their documented domain
failures, not arithmetic overflow.

## Parsing

`parse_int`, `parse_float`, `parse_bool`, `parse_date(s, format)`,
`parse_datetime(s, format, zone)` and `as_enum(s, E)` return `T`.
Text that is not a value of that type is a `parse-failure` error. It is a
static error when the text is a [constant](types.md#constants),
and a dynamic error otherwise. Missing input stays missing.

`invalid = none` makes any parser return `T?`, with `None` for text that does
not parse, to handle with `match` or `??`. Each parser has an alias that does
this by default: `parse_date_or_none(s, format)` is
`parse_date(s, format, invalid = none)`. `invalid = error` is the default.

Numeric parsers consume the whole string and do not depend on the locale.
`Int` text is an optional sign and decimal digits. `Float` text is an optional
sign, decimal digits with an optional decimal point before, between or after
them, and an optional exponent such as `e3` or `E-3`. Spaces, digit
separators, `NaN` and `Inf` are not accepted, and neither is a number outside
the Int range or too large for a finite `Float`. Boolean text is `TRUE`
or `FALSE`. Enum parsing matches the declared stored value exactly (parse numeric or
Boolean stored values with the corresponding primitive parser first). Date
and time parsers follow the formats and zone rules below; ambiguous or
nonexistent local times require the same explicit strategies as construction.

## Missing values

`coalesce(x, fallback)` selects the first present value, using compatible
common types and returning a present result when the fallback is present.
The fallback is evaluated only where needed. `some(x)` and `none(x)` return
present Bool, including for already nonoptional inputs, and refine presence.

## Strings

`str_length`, `str_to_lower`, `str_to_upper`, `str_trim`, `str_pad`,
`str_sub`, `str_starts`, `str_ends`, `str_detect`, `str_extract`,
`str_extract_all`, `str_replace`, `str_replace_all`, `str_split`.
Concatenation is interpolation. Text is valid UTF-8; lengths, substring
indices and padding count Unicode code points (one-based inclusive
substrings), not bytes or grapheme clusters. Case and whitespace operations
use the locked Unicode version, independent of locale. No implicit Unicode
normalisation. Search returns Bool; extraction returns String? or [String]
for all matches; splitting returns [String], including empty fields.
Replacement and regex matches use the common regex semantics below. String
ordering is UTF-8 byte order.

## Paths

`absolute(p)` takes a constant `Path` and returns the `String` it resolves to
([Reading and writing](tables.md#reading-and-writing)).

## Regex

Literal characters, `.`, character classes and ranges, `\d \w \s` and
negations, `^ $`, groups, non-capturing groups, named groups, alternation,
and `* + ? {m,n}` with lazy forms. Each explicit repetition count is at most
1000. A quantified expression may expand to at most 1000 atoms, counting all
alternatives and nested repetitions. For an unbounded repetition the minimum
count is used, with at least one copy counted. No backreferences or lookaround.
`str_detect` and `matches()` take a [constant](types.md#constants) that is either
a `Regex` or a `String`. `r"..."` is a pattern, and patterns are validated
statically. `"..."` is plain text and matches exactly that text anywhere in the
value, so `str_detect("3x5", "3.5")` is `FALSE` and `str_detect("3x5", r"3.5")` is
`TRUE`. Match leftmost-first,
nonoverlapping; dot excludes newline, anchors match the string boundaries, and
shorthand classes use ASCII digit/word/whitespace definitions on every target.
Unicode text is otherwise matched by code point. Unmatched extraction is `None`, not an
empty string; all-match functions return empty vectors when no match exists.
A dialect without a matching lowering rejects the construct rather than
inheriting conflicting regex semantics.

## Dates and times

`today()`, `now()` (top-level effects), `year`, `month`, `day`, `wday`, `yday`,
`hour`, `minute`, `second`, `floor_date(x, unit)`, `to_zone`,
`hours`, `minutes`, `seconds` (durations), `days`, `months`, `years`
(periods), `between(x, lo, hi)` (inclusive bounds).
Use the proleptic Gregorian calendar, Monday = 1 for `wday`, and one-based
month/day/year-day. Calendar operations and formatting use the locked zone
database; `to_zone` preserves the instant. `floor_date` rounds down to the
start of the given calendar/time unit in the value's zone. Unsupported date
ranges or timestamp precision are capability errors, not silent truncation.
Dates run from 0001-01-01 to 9999-12-31 in every dialect. A date literal
outside that range is a syntax error. Parsing or computing a date outside it
is a capability error in the reference evaluator and in sessions. This is a
limitation of Python's `datetime.date`, not a design choice;
see [Wider date range](future.md#wider-date-range).
See [Types](types.md#dates-and-times) for arithmetic and DST rules.
`floor_date` units are `"year"`, `"month"` and `"week"` (weeks start on
Monday), and for a date-time also `"day"`, `"hour"` and `"minute"`; the unit is a
[constant](types.md#constants). `parse_date(s, format)`
takes a constant format in ISO 8601 notation: `YYYY` is a four-digit year, `MM` a two-digit
month and `DD` a two-digit day, each written exactly once, and every other
character matches itself, as in `"DD/MM/YYYY"`. Any other run of `Y`, `M` or
`D` is an error, and so are the lowercase letters `y`, `m`, `d`, `h` and `s`:
ISO 8601 writes dates in uppercase and times in lowercase, so `mm` is
minutes. The format is checked statically and consumes the whole string.
Text that does not match, or names no real date such as `2026-02-30`, is a
[parse failure](#parsing). A real date outside the supported range is a
capability error even with `invalid = none`.

`parse_datetime(s, format, zone)` takes the same notation with times: `hh`, `mm`
and `ss` are a two-digit hour, minute and second, as in `"YYYY-MM-DD hh:mm:ss"`.
`ss.s` also matches one to six digits after the point; seven or more are a parse
failure, so nothing is rounded. `Z` matches an offset from UTC, as in
`"YYYY-MM-DDThh:mm:ssZ"`: `-08:00`, `-0800`, or a plain `Z`, which means UTC. A
format with `Z` needs an offset in every row.

Text without an offset is read in `zone`. An offset sets the instant, and `zone`
is then only the zone of the result's type, which decides how it is shown. It is
not an error when the two differ.

## Vectors

`n_col(t)` returns the number of columns of a table
([Tables](tables.md#keys-and-joins)).

`length(xs)` returns Int; `rev`, `sort` and `unique` return vectors of the
input element type (`unique` retains first occurrences); `sort` uses the
common ordering with missing last. `map(xs, f)` maps a pure unary function;
`keep(xs, f)` retains elements whose predicate is true, requiring a missing
policy for optional predicates; `reduce(xs, init, f)` folds left in vector
order, returning `init` on empty input; each accumulator has the inferred
common type of `init` and `f`'s result. `seq(from, to, by)` is inclusive of
reachable endpoints, has nonzero step and compatible numeric inputs;
inconsistent step direction yields an empty vector. `x in set` uses exact compatible
relational equivalence on present values; missing operands follow ordinary
optional comparison semantics (a present match determines TRUE, otherwise
unknown if a candidate is missing). `assert_key`, `desc`, `across`,
`across_row`, selectors,
`Table`, `expand` and `complete` are contextual operations defined in
[Tables](tables.md). Seeding and random effects are in [Dialects](dialects.md).
