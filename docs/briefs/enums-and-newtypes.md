# Enums, newtypes and `parse_enum`

**Status:** Building. The author settled the [decisions](#decisions) on
24 December 2026. For `0.0.0-alpha.3`, roadmap items 1, 3 and 15.


**Changed on 30 December 2026.** The author removed undeclared enums. Every enum
is declared with `type`, `as_enum(x, E)` replaces `parse_enum(x, enum = E)`, and
renaming is an ordinary `match` that returns constructors. Decision 4 and
[Renaming arms and undeclared enums](#renaming-arms-and-undeclared-enums) below
are history where they say otherwise. [Types](../spec/types.md#variants-and-enums)
has the rules.

## Objective

Declared enums and newtypes work in expressions, columns, files and joins on
every target, `parse_enum` completes the enum side of the parsers, and a column
can become an enum of listed levels. This also unblocks the two table cases left in
[the transformation grammar](transformation-grammar.md#handoff) and the
contract cases that need nominal types.

Read first: [Types](../spec/types.md#variants-and-enums),
[Syntax](../spec/syntax.md), [Tables](../spec/tables.md),
[Parsing](../spec/stdlib.md#parsing) and
[Contracts](../spec/contracts.md#physical-and-nominal-types).

## Settled by the specification

- Enums are nominal and stored as distinct values of one primitive type.
- `schema = {status: Status}` parses exactly, so an unknown value is an error
  in Rupam. Target programs do not check.
- `parse_enum` takes the stored value and has an `_or_none` alias.
- Join keys need the same nominal type.
- Newtypes order only with `deriving (comparable)`, so `arrange(id)` on a plain
  `PatientId` is an error.

## What existed on 24 December 2026

- Variants parsed without stored values, and newtypes did not parse
  (`lib/parser.mly`).
- Enums were not comparable (`admits` in `lib/types.ml`).
- Schemas accepted only primitives (`declared` in `lib/source.ml`).
- A lone enum value was a tagged list in R and a tuple in Python (`Construct` in
  `lib/r_host.ml` and `lib/python_host.ml`).
- The checker accepted an enum in `mutate`, and dplyr lowering then rejected it.
  Seen on a build of 22 December 2026 whose commit was not recorded.

## Decisions

The examples use `type Size = | Low | Mid | High`.

1. **An enum is unordered by default, and its column has the target's
   categorical type.** The author changed this on 25 December 2026; enums were
   to be ordered by declaration.
   - In R the column is `factor(size, levels = c("Low", "Mid", "High"))`, and in
     Python `pl.col("size").cast(pl.Enum(["Low", "Mid", "High"]))`.
   - `type Size = | Low | Mid | High deriving (comparable)` declares an order,
     and its R column also has `ordered = TRUE`. Polars has one kind of enum.
   - `<`, `max`, `min`, `rank`, `slice_max` and `slice_min` need an ordered enum.
     On an unordered one they are static errors that say how to declare an order.
   - `arrange`, `sort` and `order_by =` follow the listed order of the levels for
     both kinds.
2. **A shared constructor is qualified.** With `type A = | Yes | No` and
   `type B = | Yes | Unsure`, `No` stays bare and `Yes` is `A.Yes` or `B.Yes`.
   Resolving it from context could make a result depend on inference order,
   which [Types](../spec/types.md#contextual-requirements) forbids.
3. **Columns hold constructor names and files hold stored values.** For
   `type Smoker = | Never = 0 | Current = 1`, reading gives
   `factor(x, levels = c(0, 1), labels = c("Never", "Current"))`
   and
   `pl.col("x").replace_strict({0: "Never", 1: "Current"}, return_dtype=pl.Enum(["Never", "Current"]))`.
   Written files hold `0` and `1`. An enum without a mapping is written as a
   Parquet dictionary.
4. **`as_enum` is in alpha.3 and lists its levels, and `enum_reorder` reorders
   an enum.** The author changed this on 24 December 2026.
   - `as_enum(island, levels = ["Torgersen", "Biscoe", "Dream"])` and
     `enum_reorder(size, levels = [High, Mid, Low])`. The order of `levels` is
     the listed order of the enum. `as_enum` gives an unordered enum unless
     `ordered = TRUE` is given.
   - `enum_reorder` keeps the type. For an unordered enum it changes only the
     listing. For an ordered enum it changes what `<` means, so `<`, `max`,
     `min` and `bind_rows` across two different orders are static errors that
     show both, while `==`, `match` and joins accept them.
   - The levels are written in the program, so the type does not come from the
     data and the lock has no levels to commit.
   - Both are `match` in typed Core, with one exhaustiveness rule and one set of
     diagnostics. `as_enum` is a match on text with one arm per level. In a
     session, a value outside the levels is an error. `enum_reorder` is a total
     match, so a missing, repeated or unknown level is a static error.
   - A listed level that the data lacks is allowed.
   - Lowering prints the native `factor` and `pl.Enum`.
   - Levels are still matched as literals:
     `match island { "Biscoe" => 1, "Dream" => 2, "Torgersen" => 3 }` is
     exhaustive without `_`, and a misspelled level is an error. To share an
     enum across tables, declare it and use `parse_enum`.
   - `as_enum` also accepts `match` arms, to rename levels as it converts, as
     [settled below](#renaming-arms-and-undeclared-enums).
5. **Text is the constructor name or the bare base value.** `"{smoker}"` gives
   `Current` and `"{id}"` gives `5`. `Int(smoker)` gives the stored value. The
   REPL shows `PatientId(5)`.
6. **Variants with fields wait.** In a column they are an
   `unsupported-column-type` error, with a pending conformance case.
7. **A newtype wraps one required `Int`, `Float`, `Bool`, `String`, `Date` or
   `Time`**, optionally refined. These are the types a file column can hold.

## Renaming arms and undeclared enums

The author settled both on 25 December 2026.

- `as_enum` takes an ordinary `match` in place of `levels`. The order of the
  arms is the order of the levels, arms with the same result share a level,
  writing `levels` as well is an error, and a value that no arm covers is an
  error in checked execution.
- `as_enum` returns an undeclared enum whose type is its list of levels and
  whether it is ordered. It is unordered unless `ordered = TRUE` is given, which
  works with `levels` and with `match` arms.
- A text literal names a level of an undeclared enum beside a comparison or
  `in`, and in `match`. A declared enum keeps its constructors, and a String
  variable beside an enum stays a type error.

```rupam
sizes |> mutate(size := as_enum(match code {
  "s" | "small" => "Small",
  "m" => "Medium",
  "l" => "Large"
}))
```

- The levels are the arms' results in the order written, here Small, Medium,
  Large. Two arms with the same result share a level, placed at the first.
- Every result is a text literal. The match needs no `_`: as with `levels`, a
  value that no arm covers is an error in checked execution.
- Writing `levels` as well is an error, because the arms already give the order.
- It adds no grammar. The cost is that a `match` directly inside `as_enum` may
  omit `_` over text, which it may not do elsewhere.

Output:

```r
sizes |> mutate(size = factor(code,
  levels = c("s", "small", "m", "l"),
  labels = c("Small", "Small", "Medium", "Large")))
```

```python
sizes.with_columns(size=pl.col("code").replace_strict(
    {"s": "Small", "small": "Small", "m": "Medium", "l": "Large"},
    return_dtype=pl.Enum(["Small", "Medium", "Large"])))
```

`parse_enum` and `as_enum` with `levels` or literal arms share one typed Core
node, a list of values and the level each becomes, which prints as `factor`,
`replace_strict` or a cast. Arms with ranges, guards or `_` are an
ordinary `match` whose uncovered case is a parse failure.

`enum_reorder` and the checker's tracking of an order are not built yet. Until
then, two undeclared enums are the same type only when their levels are listed
alike.

## Library behavior that lowering must handle

Checked with dplyr 1.2.1, tidyr 1.3.2, arrow 24.0.0, R polars 2.1.0, tidypolars
0.20.0 and Python polars 2.2.0:

- `factor()` turns an unknown value into `NA`. A strict Polars cast fails, and
  `strict = FALSE` gives a missing value.
- dplyr's `if_else` and `case_when` over an ordered factor and a text constant
  return text, so constants need the factor type too.
- tidypolars does not translate `factor()`. Cast in a step of its own,
  `$with_columns(pl$col("size")$cast(pl$Enum(levels)))`.
- tidypolars `if_else` fails on enum columns; `case_when` works. A branch with
  missing text turns the result into text, so the cast comes last.
- tidypolars compares two text expressions as text, so an enum that no column
  holds yet is stored in a column before it is ordered.
- tidypolars `complete` leaves out unused levels, and `tidyr::complete` keeps
  them. Join with the levels instead.
- An ordered factor converted to Polars becomes `Categorical`, and a Polars enum
  collected into an R data frame has its levels in order of appearance.
- Python Polars does not join or concatenate enums with different levels.

In R, model functions give ordered factors polynomial contrasts. A model
lowering has to choose its contrasts explicitly.

## Order of work

Each is its own pull request, green on every target.

| Step | Content | Cases |
|---|---|---|
| 1 | Newtypes | `newtype-needs-unwrapping`, `joining-different-key-types` |
| 2 | Stored values, ordering, qualified and backtick constructors | `enum-order`, `enum-stored-values`, `constructor-shared-by-types`, `constructor-shared-needs-type`, `constructor-quoted`, `sort-needs-an-order` |
| 3 | Enum columns on every target and in sessions | `enum-column-sorts`, `enum-column-compares`, `enum-column-groups`, `enum-column-joins`, `enum-column-missing`, `enum-column-computed`, `enum-column-text`, `enum-column-reshapes`; corrects `range-match-produces-enum` |
| 4 | Enums in schemas and writers, `parse_enum` | `enum-schema`, `enum-schema-unknown-value`, `parse-enum`, `parse-enum-column`, `parse-enum-stored-types`, `parse-enum-unknown-constant`, `parse-enum-unknown-value`, `parse-enum-needs-enum` |
| 5 | Unused levels | `expand-over-enum-levels`, `expand-nesting-enum-observed`, `expand-keep-enum-with-missing`, `expand-keep-enum-without-missing`, `complete-keep-enum-with-missing`, `complete-keep-enum-without-missing`, `complete-over-enum-levels`, `complete-enum-levels-in-groups`, `pivot-levels-from-enum`, `pivot-stated-enum-levels`, `pivot-level-of-another-type` |
| 6 | `as_enum` with levels or renaming arms, level text | `enum-from-data*`, `enum-renames-*`, `enum-level-text-*` |
| 7 | `enum_reorder` | `enum-reorder` |

Outside a table, step 2 keeps an enum value as its constructor name, in R and in
Python. Equality and text need nothing more, and `<`, `sort`, `max` and `min`
look up positions in the list of levels. Step 3 gives columns the ordered type.

`expand` and `complete` with `missing = keep` on an optional enum always add
`None`, whether or not a row is missing, so the rows never depend on the data.
The author settled this on 25 December 2026.

Contract `values` enums, `types =` and shared key domains wait for contracts,
with `enums-two-contracts` and `contract-entity-keys`.
