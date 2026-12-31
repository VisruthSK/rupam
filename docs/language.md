# The language

rupam infers every type, never mutates a value, and writes every call the same
way: `f(a, b, name = c)`. This page covers the core language. Tables are in
[tables.md](tables.md).

## Values

```text
42   1_000_000      # Int
3.5  1e-3           # Float
"Ridge"             # String
TRUE  FALSE         # Bool
None                # a missing value of any type
(1, "a")            # tuple
[1, 2, 3]           # List<Int>
{station = "Marsh", altitude = 1210}   # record
```

`/` always gives a `Float`. An integer literal becomes a `Float` when it
meets one, so `x > 10` works for a decimal `x`, but only when the value is
exactly representable. Otherwise `Int` and `Float` never mix.

A value of type `T?` may be missing. Present values of type `T` are accepted
wherever a `T?` is expected, so there is no `Some` to write. Arithmetic,
comparisons and function calls on a `T?` give a `T?` that is missing where the
input is:

```text
cost: Float? := None
cost * 2.0                 # None : Float?
coalesce(cost, 0.0)        # 0.0 : Float
```

## Bindings and functions

```text
threshold := 2.0
square(x) := x * x
clamp(x, lo, hi) := if (x < lo) lo else if (x > hi) hi else x
twice := fn(f, x) f(f(x))
rounded := round(_)          # a function of the hole

area := {
  r := 2.0
  3.14159 * square(r)
}
```

A top-level item ends at the end of a line once it is complete, or at `;`. A
line that ends in an operator, `=`, `=>`, `,` or an open bracket continues, and
so does a line followed by one starting with `|>`, `else` or a closing bracket.

`x |> f(a)` is `f(x, a)`, and `x |> f(a, _)` puts `x` in the hole. With two
holes, `x |> f(_, _)` fills the first and leaves a function of the second.

Any comma-separated list can end with a comma, so `f(a, b,)`, `[1, 2,]` and
`fn(x, y,) x + y` are fine.

`{site, n}` is short for `{site = site, n = n}`. Backticks quote any name:
`` `price per unit` ``.

## Annotations

They are optional and checked when present.

```text
shift(δ: Float): Float := δ + 1.0
label(r: {name: String, ...rest}) := r.name
```

Types are written `Int`, `Float`, `String`, `Bool`, `T?`, `List<T>`,
`(A, B)`, `A -> B` and records `{a: A, ...row}`.

A number type can carry a bound:

```text
type Positive = Float > 0
type SmallCount = Int <= 100
type NonZero = Float != 0
type Probability = Float in 0..1
```

Passing a value that might fall outside the bound is an error until a
filter or a branch rules it out.

## Records

A function that reads `r.station` accepts any record with a `station` field:

```text
station(note) := note.station
station({station = "Ridge", altitude = 1210})
station({station = "Marsh", flooded = TRUE})
```

## Variants

```text
type Reading<a> =
  | Measured(value: a)
  | Offline
  | Fault(reason: String)
```

Constructors start with an uppercase letter and are called like functions:
`Measured(0.5)`, `Fault("calibration expired")`.

## Pattern matching

```text
group(age) := match age {
  ..<18 => "child",
  18..<65 => "adult",
  65.. => "senior",
}

assess(reading) := match reading {
  Measured(value) if value < 0.0 => "below baseline",
  Measured(_) => "usable",
  Offline | Fault(_) => "unavailable",
}
```

A pattern can be `_`, a name, a literal, a range, a constructor, `Some(p)` or `None`, a tuple, a record `{a, b}`, a set
of alternatives `p | q`, or `name @ p`, which binds the whole value. An arm
can end in a guard, `if condition`. `match a, b { p, q => ... }` matches two
values at once.

Every `match` must be exhaustive, and the error names a case you missed:

```text
error: 3:3: Non-exhaustive match. Missing case Measured(None)
```

Ranges that cover every number count as exhaustive, as in `group` above.
Guarded arms don't count.

## Ranges

A bound is included unless a `<` next to the dots leaves it out:

| Range | Interval |
| --- | --- |
| `a..b` | $[a, b]$ |
| `a..<b` | $[a, b)$ |
| `a<..b` | $(a, b]$ |
| `a<..<b` | $(a, b)$ |
| `a..` | $[a, \infty)$ |
| `a<..` | $(a, \infty)$ |
| `..b` | $(-\infty, b]$ |
| `..<b` | $(-\infty, b)$ |

`1..5` on its own is the vector `[1, 2, 3, 4, 5]`, and `x[2..]` and `x[..<4]`
slice a vector. You can write `=` next to the dots to spell out an included
bound, as in `1=..=5`; it means the same thing and `rupam fmt` leaves it alone.

## Operators

From tightest to loosest: calls and field access, `^`, unary `-`, `* / %`,
`+ -`, comparisons and `in`, `not`, `and`, `or`, `|>`. Comparisons don't
chain, and `-x^y` is an error: write `-(x^y)` or `(-x)^y`.

```text
region in ["North", "South"]
```

## Standard library

Numbers: `abs`, `sign`, `sqrt`, `exp`, `log`, `log2`, `log10`, `floor`,
`ceiling`, `trunc`, `round`, `pmin`, `pmax`. Missing values: `coalesce`,
`some`, `none`. Text: `str_length`, `str_to_lower`, `str_to_upper`,
`str_trim`, `str_starts`, `str_ends`, `str_detect`. Inside table verbs you
also get the reductions `sum`, `mean`, `median`, `var`, `sd`, `min`, `max`
and `n_distinct`.

## Dates

```text
d"2026-07-04"                      # Date
year(d), month(d), day(d)          # 2026, 7, 4
wday(d), yday(d)                   # 6 (Monday is 1), 185
floor_date(d, "month")             # d"2026-07-01"; also "year" and "week"
d + days(3), d - months(1)         # Duration and Period arithmetic
d"2026-07-04" - d"2026-07-01"      # 3 (days)
parse_date("04/07/2026", "DD/MM/YYYY")   # d"2026-07-04" : Date
parse_date_or_none("soon", "DD/MM/YYYY") # None : Date?
t"09:30"                           # Time, shown t"09:30:00"
hour(t"23:59:59"), minute(t"23:59:59"), second(t"23:59:59")   # 23, 59, 59
t"09:30" < t"17:00"                # TRUE
opening := t"09:30"
"opens at {opening}"               # "opens at 09:30:00"
```

Formats follow ISO 8601 (ISO 8601-1:2019, *Date and time — Representations
for information interchange*). The standard writes a date as `YYYY-MM-DD` and
a time as `hh:mm:ss`. Dates are uppercase and times lowercase, so `MM` is the
month and `mm` is minutes.

`parse_date` takes such a picture: `YYYY` is the four-digit year, `MM` the
two-digit month and `DD` the two-digit day, each written once, and every
other character must appear as written. Rupam checks the picture before
running anything. A lowercase picture such as `"dd/mm/yyyy"` is an error,
not a picture that never matches. Text that does not fit the picture, or
names a day that does not exist such as `"2026-02-30"`, is an error, reported
before anything runs when the text is written in the program. To handle such
text yourself, use `parse_date_or_none`, or `parse_date` with
`invalid = none`, and `match` on the result:

```
match parse_date_or_none(text, "YYYY-MM-DD") { Some(day) => day, None => d"2000-01-01" }
```

R and Python receive the equivalent `%d/%m/%Y`. Dates run from 0001-01-01 to
9999-12-31.

A `Time` is a time of day in whole seconds, written `t"hh:mm"` or
`t"hh:mm:ss"` on the 24-hour clock from `00:00` to `23:59:59`; `t"24:00"` and
`t"9:30"` are errors. Times compare and sort in clock order. A `Time` cannot
be a table column yet; time columns arrive with `DateTime`.

## Running programs

```sh
rupam run --target python-polars examples/field-notes.rp
```

`rupam run` compiles the program and runs the target program, which prints
the value of every top-level expression. `rupam compile` writes the target program
instead. [examples/language-tour.rp](../examples/language-tour.rp) holds every
example on this page.
