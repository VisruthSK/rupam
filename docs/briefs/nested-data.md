# Nested data

A cell may hold a record or a vector, inside each other to any depth, so that
JSON from a web API reads into a typed table. A cell never holds a table. The
author has settled the whole design: the 15 decisions below on 25 December 2026,
the R array parser on 30 December 2026, and on 31 December 2026 the `...` marker,
paths through missing records and the rule for R speed. Nothing is built yet.

The acceptance programs are the three case studies in
[Hierarchical data](https://r4ds.hadley.nz/rectangling.html) in R for Data
Science: `gh_repos`, `got_chars` and `gmaps_cities`. The seven B2T2 items that
need several values in a cell must pass too.

## Design

Four additions cover all of it.

| Addition | Meaning |
| --- | --- |
| Record and vector columns | a column may have type `{...}` or `[T]` |
| `read_json(path, schema = ...)` | an array of records, or one record per line |
| `unnest(t, column, ...)` | one row for each item; the column becomes the item |
| `nest(t, name := columns, by = keys)` | one row for each key, with a vector of records |

There is no verb to widen a record. The checker knows its fields, so a program
reads them: `owner.login`. This also removes the name collision that stops the
tidyr version of `gh_repos`, because `id` and `owner.id` are different paths.

### GitHub repositories

```text
type Owner = {login: String, id: Int, ...}
type Repo = {id: Int, full_name: String, owner: Owner, description: String?, ...}

repos := read_json("gh_repos.json", schema = {value: [Repo]}) |>
  unnest(value, empty = drop) |>
  select(
    id := value.id,
    full_name := value.full_name,
    owner := value.owner.login,
    owner_id := value.owner.id,
    description := value.description
  )
```

The file is an array of arrays. An item that is not a record becomes a record
with one field, `value`.

### Characters and their titles

```text
type Character = {id: Int, name: String, titles: [String], aliases: [String], ...}

characters := read_json("got_chars.json", schema = Character)

titles := characters |>
  select(id, title := titles) |>
  unnest(title, empty = drop) |>
  filter(title != "")
```

Each list becomes a table with the character's `id`, which joins back.

### Cities

```text
type Point = {lat: Float, lng: Float}
type Place = {formatted_address: String, geometry: {location: Point, ...}, ...}
type City = {city: String, json: {results: [Place], status: String}}

places := read_json("gmaps_cities.json", schema = City) |>
  select(city, place := json.results) |>
  unnest(place, empty = keep) |>
  select(
    city,
    address := place.formatted_address,
    lat := place.geometry.location.lat,
    lng := place.geometry.location.lng
  )
```

With `empty = keep`, a city without a result stays, and its `address`, `lat`
and `lng` are optional.

## Decisions

All of these are settled.

1. **Fields of an optional record.** `r.f` on an optional record is optional.
   A path uses plain dots at any depth, and one missing record on the way makes
   the whole path `None`. Today `lookup(...).size` is a `type-mismatch`, because
   the record may be missing. API records are often missing whole, and `match?`
   for every step would hide the path.
2. **Computed columns in `select`.** `select` accepts a field path after `:=`,
   and nothing else computed. Otherwise every program needs a `mutate` and then
   a `select`. Today `select(new := old)` only renames.
3. **Empty and missing lists in `unnest`.** `empty = drop` or `empty = keep` is
   required when the program does not say why every list has an item. `keep`
   gives one row with `None`. A missing list follows `missing =`, as elsewhere.
   tidyr drops these rows unless told otherwise.
4. **Lists that line up.** `unnest(a, b)` takes the items in pairs. Different
   lengths in a row are an error in the session. Nothing is recycled.
5. **Missing fields and null.** Both are `None`, and the field is `T?`. A
   program that must tell them apart is rare, and neither Polars nor R keeps the
   difference.
6. **Fields the schema does not name.** A record type ending in `...` ignores the
   others. Without it, another field is an error. A CSV schema names every
   column, but `gh_repos` has 68 fields.
7. **Values of different types in one field.** This is an error that gives the
   path and the line. Declaring the field `String` reads scalars as text. A
   field that is sometimes a list and sometimes a scalar stays unsupported until
   a real case asks for it.
8. **Where the type comes from.** The rule is the one for CSV. Without
   `schema =` the whole file is examined, the table is marked inferred,
   `rupam schema` prints the type, and the lock records it. A field that is only
   ever null or an empty list has no type, so it needs one from the schema.
9. **Large numbers.** The rule is the one for CSV. An integer outside `Int`,
   that is beyond 2^53 − 1, is an `int-range` error, and `String` reads its
   exact digits. It is never rounded.
10. **A repeated key in one record.** This is an error. Polars and the R parsers
    silently keep the first value, so the session checks for it.
11. **The order of a nested vector.** `nest` needs a total order within each
    group, as `pull` does, because a vector has positions and an unordered table
    has none. The B2T2 programs arrange first. The alternative was an unordered
    collection type, which is a much larger change.
12. **Equality, grouping and joins.** Records and vectors in a column compare by
    value, as they already do outside a table. They are rejected as keys of a
    group, a join or `arrange`. Use a field instead.
13. **Every other column in `nest`.** The columns take any selector, so
    `nest(students := -key, by = key)` nests every column but the key. `key` may
    be a helper's key parameter, and `-[a, b]` excludes several columns. There
    is no `everything()` selector.
14. **Writing.** Parquet and `write_json` keep nesting. CSV rejects a nested
    column and names the field paths to select.
15. **Reading an array of records in R**, below.

An object around the records, such as `{"data": [...], "next": ...}`, needs
nothing new. It reads as a table with one row, and `unnest(data)` follows.

## What each target stores

| Target | Record | Vector | `unnest` |
| --- | --- | --- | --- |
| Reference | record value | list value | direct |
| python-polars | `Struct` | `List` | `explode` |
| r-tidypolars | `Struct` | `List` | Polars `explode`; tidypolars has no `unnest_longer` |
| r-dplyr | data frame column | list column | repeat the rows, then combine the items |

In a trial, tidypolars rejected both `owner$login` and a Polars field expression
inside `mutate`, so field access needs a small runtime function there, like
`rp_product`. Polars' own `explode` worked.

Behavior the generated code must control, observed with Polars 2.2.0:

- By default `explode` drops a row whose list is empty and keeps one whose list
  is null. Generated code always sets `empty_as_null` and `keep_nulls`.
- With an inferred schema, mixed numbers and text silently become text, and a
  field first seen after the inferred lines is silently dropped. Generated code
  always passes the whole schema.
- With a schema, a value of the wrong type and an integer past 64 bits are
  errors. An integer between 2^53 and 2^63 is kept exactly, so the session must
  check the `Int` range itself.
- Columns exploded together must have equal lengths, or it raises `ShapeError`.

In R, `jsonlite` rounds 2^53 + 1 unless given `bigint_as_char = TRUE`, and
`arrow` reads 2^63 as a double, which cannot hold every integer of that size.

## Speed

One laptop, with other builds running, so only large differences mean anything.
The file is generated in the shape of `gh_repos`: 100,000 records of 33 fields,
with an owner record, a list of topics and a list of label records, 182 MB.
Times are medians of three to twenty runs unless marked.

| Step | Polars from Python | R |
| --- | --- | --- |
| Read one record per line | 1.4 s | 8.0 s with `arrow` |
| The same, three fields used | 0.7 s | 9.6 s with `arrow`, which reads every field anyway |
| Read one array | 9.1 s | 30.6 s with `jsonlite`, into R lists (one run) |
| Convert four nested columns to a tibble | not needed | 12.5 s from `arrow` |
| Read lines, take four fields, make a tibble | not measured | 1.3 s with `polars` |
| Read lines, `unnest` topics, make a tibble | not measured | 1.2 s with `polars` |
| Read `owner.login` | 6 ms | under 10 ms |
| `unnest` 200,000 topics | 4 ms | 9.0 s with `unnest_longer`, 1.9 s by repeating rows |
| `unnest` 100,000 label records | 5 ms | 4.9 s with `unnest`, 6.0 s with `list_unchop` (one run) |

After `jsonlite` parsed the array, taking `id` and `owner.login` from its lists
took 4.0 s and unnesting the topics 0.7 s (one run each). Parsing line by line
is much slower: 18 s for only 20,000 lines, plus 21 s for `unnest_wider`.

What follows from this:

- Polars is fast with native operations and needs no design of ours. Generated
  Python should use `scan_ndjson` with only the fields the program reads.
- One array is six times slower than lines in Python. The R `polars` package
  has no reader for an array at all, so this affects r-tidypolars too.
- In R, `polars` reads and flattens lines about seven times faster than `arrow`
  only reads them.

### Reading an array of records in R

The case studies are lists of records, which are arrays when saved as JSON. An R
target that reads only lines would fail these acceptance programs.

- A. A parser package reads the array, and generated code takes the paths the program
  uses from the lists.
- B. Rupam writes a copy of the array as lines, as part of locking the input,
  and every target reads the copy. Fast everywhere, but a target program then
  depends on a file that the analyst did not supply.
- C. An array is an `unsupported-feature` in R.

Decided: A for an array, and for lines `scan_ndjson` in r-tidypolars and
`arrow` in r-dplyr. This is exact everywhere.

Decided: the parser is `yyjsonr`. It is less well known than `jsonlite`, but on
this file it is about 80 times faster and uses a third of the memory. On 26
December 2026, three parsers read a 17 MB array of 80,000 nested records on a
busy laptop, so only the comparison counts:

| Parser | Time | Peak R memory | Known by |
| --- | --- | --- | --- |
| `jsonlite` 2.1.0 | 79 s, or 5.3 s without building columns | 277 MB | 1.45 million downloads a month |
| `yyjsonr` 0.1.22 | 1.0 s | 87 MB | 19,000, and the C library yyjson |
| `RcppSimdJson` 0.1.17 | 1.6 to 2.8 s | 92 MB | 3,700, and the C++ library simdjson |

All three read doubles and every whole number in the `Int` range exactly, and
read `null` and a missing field as `NA`. A larger whole number still lands
outside the range, so the session finds it. `duckdb` silently read 1.5 as 2 into
a whole number column, which rules it out.

### Polars' own readers

Checked with Polars 2.2.0 and an explicit schema, on small files and 400,000
random doubles. Both readers read every double exactly, whole numbers at both
ends of the `Int` range, `null`, missing fields, nested records and lists.

| Value | `read_ndjson`, one record per line | `read_json`, an array |
| --- | --- | --- |
| `1.5` in an `Int` field, nested or not | error | silently `1` |
| `1.0` in an `Int` field | error | `1` |
| `true` in an `Int` field | error | silently `1` |
| 2^64 in an `Int` field | error | silently missing |
| `5` in a `String` field | silently `"5"` | silently `"5"` |

R `polars` 2.1.0 has only the reader for lines. So r-tidypolars reads lines with
Polars and an array with `yyjsonr`. In Python, checked execution must not trust
`read_json` with a schema: it has to check the kinds of the values itself. On
every target it has to find a number in a `String` field.

### Making R fast

Generated R uses native vectorized code and `yyjsonr` where the gain is obvious.
It adds no layer of helper functions and no tuning without a measurement.
Repeating the rows and combining the items took 1.9 s where `unnest_longer`
took 9.0 s, so r-dplyr does that.

## Order of work

Each step is a pull request of medium size with one theme. It has fixtures on the
reference and every target, and its semantics in `formal/`, with proofs where
they are small. Anything Rupam can express is a definition in `library.rp`, and
each pull request counts its definitions and built-ins.

1. Records and vectors in cells: column types, `Table` literals and field paths.
   This passes B2T2's `gradebookSeq` and `gradebookTable`.
2. `unnest` and `nest`. This passes `flatten` and the four grouping items, which
   are the last of B2T2. `across_row` is then redefined over a row's vector, and
   its Core constructor goes.
3. `read_json` with a schema, then inference and the lock.
4. `write_json`, Parquet, and the CSV error that names the field paths.
5. The three case studies as fixtures.

## To check while building

- The three case study files themselves. The programs above follow the
  chapter's printed structure. Check the real files, and whether their license
  allows them as fixtures, before step 5.
- Memory use on any target.
- Whether the oldest supported Polars has the `explode` options above.
