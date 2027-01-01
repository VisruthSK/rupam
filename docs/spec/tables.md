# Tables

A table has named, typed columns in a fixed schema order and, by default,
unordered rows. Schema order is deterministic and drives selector ranges,
printing and written files, but it is not part of the table's type: table
types, like record types, compare by column name. Rows form a bag (duplicates are meaningful). Its type lists
columns, refinements, keys, row-domain identity, order, and whether the schema
is established or inferred. Columns inherit the domain and order of their
rows; these properties are inferred, not separate user-visible containers.

`Table([{id = 1, site = "A"}, {id = 2, site = "B"}])` constructs a table
from a vector of records, with inferred common field types. An empty vector
requires a row-type annotation on the binding,
`t: Table<{id: Int, site: String}> := Table([])`, and gives a table with those
columns and no rows. Field names must be unique. Construction
produces an unordered table; it establishes a schema, not key uniqueness.

## Verbs

| Verb | Result |
| --- | --- |
| `mutate(name := e, ...)` | adds or replaces columns in order; each binding sees earlier ones |
| `filter(p, q, ...)` | rows selected by every predicate (`p and q and ...`) and the missing policy |
| `select(a, b, new := old, name := owner.name)` | selected columns, in order, renamed as given; a [field path](#records-and-vectors-in-cells) needs a name |
| `select(a, ..., new := old)` | the same, with every other column where `...` stands; a renamed column stays where it was, and a field path beside `...` is not supported yet |
| `rename(new := old)` | table with columns renamed in place; the library defines it as `rename(t, ...names: {...new}) := t \|> select(..., ...names)`, and a column without a new name is an error |
| `arrange(a, desc(b))` | rows sorted lexicographically; establishes order |
| `slice_head(n = 5)` | first rows, requiring total order |
| `slice_min(x, n = 5)`, `slice_max(x, n = 5)` | extreme rows with explicit tie semantics |
| `slice_sample(n = 5, seed = 1)` | rows drawn at random without replacement; the seed is required |
| `summarize(name := e, ..., by = keys)` | one row per nonempty group: keys, then summaries; one row when ungrouped |
| `count(a, b)` | `summarize(n := n(), by = [a, b])`; the library defines it as `count(t, ...keys) := t \|> summarize(n := n(), by = keys)` |
| `distinct(a, b)` | only the selected key columns, one row per distinct combination; optional keys take `missing =` as grouping keys do |
| `left_join`, `inner_join`, `right_join`, `full_join`, `semi_join`, `anti_join` | joins |
| `pivot_longer(cols = selector, names_to := k, values_to := v)` | columns to key/value rows |
| `pivot_wider(names_from = k, values_from = v, levels = [a, b])` | key/value rows to columns |
| `unnest(a, b, empty = drop)` | one row for each item of a vector in a cell |
| `bind_rows(t, ...)` | concatenate tables by column name |
| `expand(a, b)` | all combinations of supplied or observed domains |
| `complete(a, b)` | retain observations and add absent combinations |
| `validate(checks..., warn_above = r, stop_above = r)` | table after checking rows against thresholds; experimental, not a source of static facts |

- `mutate` takes scalars (broadcast) or aligned columns; `summarize` takes
  one scalar per group; `filter` takes a scalar or aligned Boolean column.
  Materialised vectors cannot be implicitly attached by position, even if
  lengths match. Use a join or a row-aligned expression in `mutate`.
- A cell never holds a table; that is an `unsupported-column-type` error. Keep
  the rows in a table of their own and join them by a key.
- Grouping exists only in `by =`, evaluated once at verb entry. The verb
  fixes a grouping witness: the group of every row as of entry. Group
  membership, and every fact the checker uses about groups (uniqueness and
  ordering within a group), refer to the witness, not to the current values
  of the grouping columns. Replacing a grouping column inside the same verb
  changes neither the groups nor those facts; uniqueness of the replaced
  column cannot discharge an ordering requirement over the witness groups.
  Group keys are column names or vectors of names; compute new keys in
  `mutate` first.
- `mutate(..., by = keys)` evaluates reductions per group and keeps every row,
  including missing-key rows as specified in [Missing values](missing.md).
- A summary's expressions see the input columns, not other summary results.
  Compute dependent summaries in a subsequent `mutate`.
- `missing =` is accepted by verbs with applicable decision points. Positional
  operations use [Order](#order). Grouped verbs also accept `group_missing =`
  (see [Missing values](missing.md)). `validate` evaluates each predicate and
  reports counts of TRUE (passed), FALSE (failed) and None (unknown), before
  applying a policy. Under `skip`, the failure fraction is failed / (passed +
  failed); under `keep` it is `None` if any predicate is unknown, otherwise
  failed / total. Under `error`, any unknown predicate fails validation before
  thresholds are applied. A zero denominator gives `None` (no evidence), not
  zero failures; report the undefined fraction and counts without applying
  numeric thresholds. A defined fraction warns above `warn_above` and fails
  above `stop_above` (thresholds in [0, 1]). It never filters rows or establishes
  static facts. Each check has its own counts and fraction, and the thresholds
  apply to each. A session prints one line per check beside the result, such as
  `warning: age > 0 failed 2 of 9 rows (0.22), above 0.1`; the value is still the
  table. Checks may read restricted columns and report their counts. The
  columns remain restricted in the result. Generated scripts leave `validate` out.
- Duplicate schema or output names are errors. A repeated selection of the
  same column is deduplicated in first-selection order unless explicitly
  renamed. Zero-column tables retain their row count. A selector that matches
  no columns is legal in `select` or `across`, but a pivot needs at least one.

## Records and vectors in cells

```text
repos := Table(
  [
    {id = 1, owner = {login = "ada", stars = 3}, tags = ["x", "y"]},
    {id = 2, owner = None, tags = []}
  ]
)

logins := repos |> select(id, login := owner.login)
```

- A cell may hold a record or a vector, inside each other to any depth. The
  column's type says so: `owner: {login: String, stars: Int}?` and
  `tags: [String]`. A verb that keeps a row keeps its records and vectors.
- `owner.login` reads one field in each row. A path uses plain dots at any depth.
  If a record on the way may be missing, the result is optional, and it is
  `None` where the record is missing. The same holds outside a table.
- A record that may be missing must have a field that is always present.
  Otherwise the type is an `unsupported-column-type` error, because dplyr stores
  a missing record as a record whose fields are all missing.
- Records and vectors cannot group, join, sort or reshape rows, or be compared by
  `distinct`. Use one of their fields.
- `Table` writes them out as literals. For now, these are errors: a computed
  record or vector in a column, a function of a whole record or vector in a
  cell, an enum inside one, and reading one from a file.
- A cell never holds a table, a tuple or a function.

## Column names

Named arguments with `=` configure a verb; named arguments with `:=` declare
output columns in verbs that accept named outputs (`mutate`, `summarize`,
`select`, `rename`, `distinct`):

```text
data |> mutate(missing := none(x), by := region, by = region)
```

The operator distinguishes the output namespace from configuration, so an
output may take the name of a configuration parameter without quoting.
Backticks only escape names that are not identifiers. Output names follow the
same sequential evaluation, name collision and schema rules whether or not
they are quoted; `select` and `rename` require a source column on the right. A
quoted and an unquoted output with the same decoded name are duplicates. An
output may coexist with a configuration of the same name. Configuration
uses bare `by`, `missing`, `group_missing` and `order_by`, never dotted
variants. Ordinary input references use `$name` when disambiguation is needed.
Outside named-output positions, quoting only escapes an identifier and does
not introduce a separate namespace. Forwarding preserves whether a named
argument is an output declaration or configuration.

- Inside a verb's arguments, a bare name resolves against the current table
  schema and lexical bindings. If both exist it is an error; `$name` selects
  the column and `^name` the binding. Outside a table-expression context a
  bare name is a binding.
- Inferred table-function parameters distinguish column expressions, key
  names, selectors and ordinary values. At the call site, a column-expression
  argument is checked against the schema of the piped (or explicit table)
  argument. It can be an arbitrary well-typed expression, not just a name:

```text
mean_by(data, value, key) := data |> summarize(average := mean(value), by = key)

sales |> mean_by(revenue, region)
sales |> mean_by(revenue - cost, region)
```

The TransformIR substitutes column-expression arguments hygienically into the
stages that consume them. Column references resolve by name against the
schema of that stage; lexical bindings retain their captured values. This
is expression substitution, not evaluation to a vector at the call site.
For example:

```text
mean_active(data, value) :=
  data |> filter(active) |> summarize(average := mean(value))

sales |> mean_active(revenue - cost)
```

Only active rows contribute. If a preceding stage replaces `revenue`, the
expression sees the replacement; a removed or incompatible referenced column
is a type error at that stage. The checker rechecks substituted expressions,
including their refinements, grouping, order and missing policies. Key-name
and selector parameters must satisfy their narrower contextual constraints.
Substitution through a join or reshape is allowed only when the referenced
columns resolve unambiguously in the descendant schema; it never aligns
independently evaluated vectors. The table argument evaluates once; deferred
expressions are pure and repeated computation may be shared within a stage.

Row-domain identity is an internal type property. Aliases, projection and
row-preserving mutation retain alignment; filtering changes the domain and
sorting changes its permutation. Joins, summaries, pivots and row binding
establish new domains. Independently materialised tables do not implicitly
combine their columns, even when related or equal in length. Use an explicit
join. The compiler uses alignment facts internally for expression evaluation.

## Selectors and across

Names, ranges (`region:cost`), exclusions (`-cost`, or `-[cost, price]` for
several columns), `starts_with(s)`,
`ends_with(s)`, `contains(s)`, `matches(r"...")` and `where(is_number)` resolve
against the schema statically. Positive selections preserve the stated
order; predicate selections preserve schema order. An initial exclusion
starts from all columns. `is_number` tests the built-in numeric constraint.

`across(selector, f)` in `mutate` or `summarize` expands to one checked
expression `f(column)` per selected column. `across(selector, (mean, sd),
names = "{col}_{fn}")` expands in column then function order. A single function
in `mutate` keeps the column name by default; multiple functions and summaries
use `{col}_{fn}` (anonymous functions need an explicit name). `names =` is a
static template with `{col}` and `{fn}`. Selections and names resolve against
the schema at entry to that `across` call. Implicit selections (predicates,
patterns and ranges) exclude the verb's grouping columns; explicitly named
key columns may be selected in `mutate` and then follow the fixed entry-group
rule. `summarize` cannot overwrite a grouping output. All expressions expanded
by one `across` read the same entry-stage values and schema; compute them
simultaneously, then install the outputs in expansion order. Subsequent verb
arguments see the new columns; selectors are not re-evaluated between generated
expressions. Accidental output-name collisions are errors. Expansion uses the
verb's grouping and missing policies and the function's inferred lifting.
No callback is needed per row.

`across_row(selector, f)` reduces the selected columns of each row to one
value: `mutate(average := across_row(starts_with("quiz"), mean))`. It is an
expression, so it may appear anywhere a verb takes a column expression.

- `f` takes one column, as in `across`: a function's name or
  `fn(x) max(x) - min(x)`. It is checked as a `summarize` over a table with
  one row for each selected column, in selection order. It must therefore
  reduce to one value, and the missing policies of its reductions apply to the
  values of one row. `first` and `last` follow the selection order.
- `f` sees only the values of its row. It cannot name another column of the
  table. A window function in it is `unsupported-feature`.
- The selected columns need one common type; `Int` and `Float` combine as
  `Float`. A selection with no column is `invalid-selector`. An enum column is
  `unsupported-feature` for now.
- `n()` in `f` is the number of selected columns, missing values included.
- Implicit selections exclude the verb's grouping columns, as for `across`.
  The rows of the table are unaffected: their number, order and keys stay.

## Keys and joins

The checker distinguishes a required unique key, uniqueness among present
keys, and uniqueness of key combinations including missing components. A primary
key is required and unique. Grouping and distinctness use exact typed
equivalence, including signed zero equivalence and componentwise missing
identity. Float keys use exact finite binary64 values, never `~=`; keys must
have a supported scalar relational equivalence. Missing join-key components
never match. Composite keys are vectors of components.

Keys come from contracts, `distinct(k)`, `summarize(by = k)`, and
`assert_key(t, k)`, which establishes required uniqueness after checking the
locked data. Grouping or distinctness of optional keys does not establish a
nonmissing primary key. `unique` in a contract establishes uniqueness among
present values only.

- `filter`, `arrange`, and `slice_head` preserve keys. `select` preserves a
  key if every component survives, updating names for renamed selections;
  `rename` updates key names. `mutate`
  preserves keys not replaced and can preserve direct copies of key
  components. Replacing a component invalidates the key unless a known
  injective transformation is proved (e.g. exact checked integer translation).
  Do not assume injectivity of floating-point arithmetic or user functions.
- Removing or replacing columns also removes their refinements and metadata
  unless the new expression establishes them. `summarize` and `distinct`
  establish grouping uniqueness; `skip` on grouping keys also establishes
  their presence in the output. `bind_rows` and reshaping conservatively
  discard input keys unless uniqueness follows from their result semantics.
Key transfer, for a key `k` of the input:

| Operation | Output key |
| --- | --- |
| `filter`, `arrange`, `slice_*` | `k` |
| `select`, `rename` | `k` under its new names, if every component survives |
| `mutate` | `k`, unless a component is replaced by an expression not proved injective |
| `summarize(by = g)`, `distinct(g)`, `count(g)` | `g` only (present under `skip`) |
| joins | the probe side's `k` when the other side's key is proved unique; otherwise none |
| `bind_rows`, pivots, `expand`, `complete` | none, unless established by the result semantics |

`lookup(t, k = v)` returns the row of `t` whose key `k` equals `v`, as a
record `{...}?`, and `None` when there is none. It requires `k` to be a known
key of `t`.

`pull(t, column)` returns the values of one column as a vector, in the table's
order. The elements are optional when the column is. A vector has positions, so
`pull` requires total order, as `slice_head` does. A restricted column is a
`restricted-output` error.

`col_names(t)` returns the column names of a table as a vector of text, in
column order. `column_names(t)` is another spelling, formatted as `col_names`.
`n_col(t)` returns how many columns there are. The checker knows both from the
table's type, so the target program holds the constant and reads no data for
it. In a helper that takes any table, the names are those of the table at each
call. `col_names` never selects columns: a computed name in a selector is an
error. Neither function can be passed as a value.

- Join keys compare identical underlying nominal types (or identical primitive
  types); optionality and refinements may differ. No numeric key promotion.

```text
orders |> left_join(customers, by = customer_id)
orders |> left_join(customers, by = (customer_id == id), unmatched = error)
students |> left_join(gradebook, by = [name, (years == age)], relationship = one_to_one)
```

- `by` is required: a name, a left/right equality, or a vector of these.
  Equalities here specify names, not ordinary numeric comparisons. Rows match
  when every key component is equal. A side whose known key uses only some of
  the components is known to be unique on all of them. An empty vector, or a
  column named twice on one side, is a `join-keys` error.
- A join must have evidence for its cardinality or state `relationship =`.
  Known right-key uniqueness suffices for left, inner and filtering joins;
  known left-key uniqueness suffices for right joins; full joins need both
  or a declaration. A semi/anti join never multiplies rows, so it needs no
  relationship declaration. Explicit relationships constrain matching rows:

| Relationship | Matches per left row | Matches per right row |
| --- | --- | --- |
| `one_to_one` | at most one | at most one |
| `many_to_one` | at most one | unrestricted |
| `one_to_many` | unrestricted | at most one |
| `many_to_many` | unrestricted | unrestricted |

- A run whose matching rows break a declared relationship fails with
  `join-relationship` before the join produces output. Unmatched rows,
  including rows with missing keys, never break a relationship.

- `unmatched = allow` is the default; `unmatched = error` requires match
  coverage of the left side for left joins, right side for right joins, and
  both sides for inner/full joins. It is unavailable for semi/anti joins.
  This differs from dplyr's dropped-row check. Missing keys are unmatched;
  a validated required foreign key may discharge the coverage obligation.
- Equality joins retain left columns followed by right non-key columns.
  Corresponding right keys are omitted; right/full joins coalesce matching
  key columns into the left key names, including right-only rows. A key's
  resulting type reflects the possible contributing source keys (left only
  for left/inner joins, right only for right joins, either for full joins);
  do not make a required coalesced key optional solely due to unmatched
  non-key columns.
- Columns from an unmatched side become optional; duplicate non-key names
  are errors, including self-joins. Rename explicitly. Semi/anti joins retain
  only the left schema and keys.
- Left/inner joins preserve left keys if each left row matches at most one
  right row; right/inner joins preserve right keys under the converse
  condition, with renamed key components as needed. Full joins conservatively
  drop input keys unless required coalesced keys are known unique on both
  sides and nonmissing. Output order is unordered for all joins.

## Reshaping and combining

- `cols` in `pivot_longer` takes columns and selectors, as `select` does, and a
  selection of no columns is a `pivot-shape` error.
  `pivot_longer` requires a common compatible type for selected columns;
  numeric promotion and optional lifting apply. The key-name column is
  `String`, the value column has the common type, and remaining columns
  retain their schema order. Output names must be distinct.
- `pivot_wider(names_from = k, values_from = v, id_cols = ids, levels = ...,
  values_fn = f, values_fill = e)` uses remaining columns as `id_cols` by
  default. Levels are explicit static strings or enum values, or inferred
  from the declared enum domain. `names_from` is String or enum; restricted
  values cannot supply generated column names, even if levels are specified.
  If neither is supplied, exploration discovers
  distinct observed names from the complete pure input at that stage, ordered
  by byte order (not physical observation order). The discovered schema is
  provisional. `:lock` or `rupam lock FILE` explicitly commits the discovered
  levels to the analysis entry; no manual source edit is needed. Show the
  proposed names and schema before commitment. A later schema change requires
  explicit relocking and downstream rechecking; a target-dependent or
  effect-dependent discovery cannot be committed as a portable schema. Supply
  explicit levels in that case. Duplicate levels, generated-name collisions,
  missing names and values outside levels are errors (missing names can be
  explicitly excluded with `missing = skip`). Each id/level cell has at most
  one observation unless `values_fn` explicitly supplies a scalar reduction.
  `missing =` then covers both the missing names and the values the reduction
  reads, as it covers the keys and the reductions of `summarize`.
  Absent cells are `None` unless a compatible `values_fill` is supplied;
  observed missing cells are unchanged. Output columns follow level order.
  Output is unique on the id combination (required key only if nonoptional).
- `unnest(a, empty = drop)` gives each item of the vector in `a` a row of its own.
  The item takes the column's place, and every other column repeats beside it.
  - `empty` is required. `drop` leaves out a row whose vector is empty. `keep`
    gives it one row where `a` is missing, so `a` is optional in the result.
  - If a vector may be missing, `missing =` is required too. `skip` leaves the row
    out, `keep` gives one row where `a` stays missing, and `error` stops the run.
  - `unnest(a, b, empty = drop)` takes the items in pairs. A row whose vectors
    differ in length is a `length-mismatch`, and so is a missing vector beside one
    that is present. A policy of `skip` removes the row before that check.
  - Rows keep their order, and the items of a vector keep theirs. If the input's
    order was total, the result's is too. Otherwise a verb that needs a total
    order needs a new `arrange`. Keys are lost.
  - A record is not unnested: read its fields.
- `bind_rows` uses the union of names in first-appearance order. Common types
  are inferred per column; absent columns become optional. Incompatible
  nominal types are errors. It does not establish order.
- `expand(a, b)` returns the Cartesian product of distinct values of those
  columns, or specified domains (`year := 2020..2026`). Known enums supply all
  declared values. `observed(a, b)` supplies only observed combinations as one domain
  in a product. The result has only domain columns and grouping uniqueness.
  A supplied domain can use reductions on the input columns, such as
  `year := min(year)..max(year)`. Such a domain must be a range or a
  list, whose bounds or items are any expressions with one value per group;
  another form is `unsupported-feature`. Evaluate it separately in each `by =` group.
  On empty input, a domain that reads the rows contributes no combinations.
  An independent domain such as `year := 2020..2026` still supplies those years
  when ungrouped. Supplied values cannot be missing and must
  have the column's type. Int vectors widen to Float for a Float column,
  including vectors supplied through bindings. A new name adds a column in `expand`; in
  `complete` it is an error. No column may appear in two domains.
- `complete(a, b, fill = {cases = 0}, explicit = new_only)` retains all input
  rows and adds combinations from `expand` that have no matching row. New
  non-domain cells are optional unless filled. Fill may target non-domain
  columns only. `explicit = all` also fills
  pre-existing missing cells; default `new_only` fills only new cells. Fill
  expressions are compatible scalar values. Missing domain values require a
  policy; `keep` includes missing as a distinct level and uses exact
  grouping equivalence for completion (not join matching). `skip` excludes
  missing values from generated domains, not from the retained source.
  With `keep`, an enum column that can be missing supplies its declared values
  and `None`, whether or not a row is missing, so the combinations do not
  depend on the data. A required enum column supplies no `None`, and other
  optional columns supply missing only where a row has it.
  Both verbs support local `by =` and return unordered tables. `complete`
  keeps the input's column order.
- Inferred-schema provenance survives transformations, including joins and
  row binding; an explicit source schema, contract, or explicitly committed
  full-snapshot schema clears the corresponding provisional provenance. A
  committed pivot schema does not by itself establish its source schemas.

## Reading and writing

```text
import contract "data-dict.yaml" as shop
orders := load(shop.orders)
visits := read_csv("visits.csv", schema = {id: PatientId, site: String, age: Int?})
raw := read_parquet("raw.parquet")
write_parquet(summary, "summary.parquet")
write_csv(summary, "summary.csv")
```

- `load` reads a contracted table ([Contracts](contracts.md)).
- Readers and writers take a `Path`. A string literal where a `Path` is
  expected is read as a path literal. A path resolves against the root: the
  nearest directory above the program that contains `rupam.toml`; for a
  program outside a project, the nearest directory with a `.here` file, an
  `.Rproj` file, `.vscode/settings.json`, `_quarto.yml`, `renv.lock`,
  `pyproject.toml`, `remake.yml`, `.projectile`, `.git` or `.svn`; or else
  the program's own directory, with a note naming it, since a generated
  script would use the folder it runs from instead. Rupam resolves every
  path before it runs code, so the REPL, sessions and `rupam run` read the
  same files from any working directory. The global configuration file does
  not mark a project. Before looking up an input, resolve `.` and `..`
  lexically as in `absolute`. A cancelled component need not exist and
  a symbolic link in that position is never followed.
- Symbolic links are not supported in paths, because they do not behave the
  same way on every operating system. Rupam never resolves one: `link/../a.csv`
  is always the `a.csv` beside `link`. What a program does with a file reached
  through a link is up to the operating system and is not portable.
- A generated script applies the same rule from its working directory when it
  runs, so it runs from inside the root. In a project, generated R starts
  with `here::i_am("rupam.toml")` and reads `here::here("data/sales.csv")`.
  Otherwise generated R computes `rp_root` once and reads
  `file.path(rp_root, "data/sales.csv")`. Generated Python computes `rp_root` once
  and reads `rp_root / "data/sales.csv"`.
- A file that cannot be read is `unreadable-input`, naming the path as
  written, the path it resolved to and the root, and the closest existing
  name when there is one.
- The lock records input and schema paths relative to the project root,
  using `..` for siblings. Inputs on another drive or UNC share retain
  their absolute paths. Generated scripts preserve explicitly absolute
  input paths. Output paths are not inputs and are not locked.
- `absolute(p)` is the `String` that `p` resolves to on the machine running
  the program, with `/` separators. It does not follow symbolic links or
  require the file to exist.
- `schema =` on `read_csv`, `read_tsv` or `read_parquet` takes a closed record
  type naming every column of the file exactly once; extra, duplicate or
  absent columns are errors, and schema order determines output order. Each
  column type is `Int`, `Float`, `Bool`, `String`, `Date` or `Time`, an alias
  or newtype over one, or an enum, optionally `?`, with no refinement. CSV and TSV
  columns are parsed as declared: `String` reads the exact text, `Float`
  accepts integers, and any other type must parse every value. A Parquet
  column must have the declared type, except that an integer column may be
  declared `String` and is read as its decimal digits. A column with missing
  values must be declared `T?`. An integer column holding a value outside the
  `Int` range is an `int-range` error unless it is declared `String` (or, in
  CSV and TSV, `Float`).
- Without `schema =` the schema is inferred and the table is marked inferred.
  Inference examines the full locked source, not only a sample. Inferred
  tables may be explored; strict `compile`, `run` and external writes require an
  established schema. An explicit lock can commit a fully discovered source
  schema, with its parsing rules and exact snapshot; otherwise supply a schema
  or contract. `rupam schema` prints a reusable schema declaration.
- CSV is UTF-8 with a header, comma separators and doubled quotes. Unquoted
  empty fields are missing; quoted empty strings are present strings. No
  implicit trimming or other missing tokens; `missing_tokens = [...]` may
  explicitly add tokens. `TRUE` and `FALSE` parse as booleans, not `T` or `F`.
  Infer the narrowest common supported primitive type, preserving leading-zero
  identifier text as strings; ambiguous types default to String. Explicit
  schemas parse exactly, including nominal wrappers, and reject malformed
  values rather than making them missing. Read raw text to clean with parsers.
- Read integers exactly (no intermediate floating-point parsing). An integer
  column holding a value outside the Int range is not inferred as `Int`, and
  reading it as `Int` fails. Reading converts NaN to `None` and rejects
  infinity; requiredness and refinements are checked after normalisation.
  Unrepresentable values fail.
- CSV writing emits `None` as an unquoted empty field and present empty String
  as `""`; quote and double embedded quotes as needed to preserve content.
  Numeric output uses a round-trip representation for the stored finite value;
  a schema is still required to restore nominal types. If a zero-column table
  cannot be represented in a host file format with its row count, reject that
  write rather than lose rows.
- Reads use locked snapshots; writes do not modify any locked input. Output
  columns marked restricted are excluded. Writing unordered rows does not
  establish semantic order. `row_id = name` on a reader with defined source
  sequence explicitly captures one-based source position as a required unique
  Int column; this does not implicitly sort the table.

## Order

Ordering is part of the inferred row-domain type, inherited by aligned
columns. Three states suffice: unordered observations, sorted observations
with possible ties (a total preorder), and totally ordered observations.
A sorted table is totally ordered if its sort key combination is known unique; exact
row duplicates still count as separate observations. An unordered bag is not
a set, and a sortable element type does not imply ordered observations.
General partial-order data structures are not needed for these verbs.

- `arrange(a, desc(b))` establishes a lexicographic order; strings sort by
  UTF-8 byte order, enums by declaration, missing values last in either
  direction. Ties carry no implied physical order. A key contained in the
  sort key combination proves totality; other uniqueness may be established on locked
  data. Do not create hidden tie-breakers or automatically sort tables.
- `lag`, `lead`, `row_number`, cumulative functions, `first`, `last`, `slice_head`,
  `pull` and `ntile` require total order for positional decisions (unless their input
  is an intrinsically ordered vector). `ntile` uses value order first; only
  ties need a total observation order. A sorted input with unresolved ties is insufficient;
  supply meaningful tie-breakers. `order_by =` on a positional operation or
  enclosing verb establishes local lexicographic order; local results map
  back to the original row domain. The requirement is within each group, so
  uniqueness of `(group keys, order keys)` suffices. Unknown uniqueness is
  checked on the locked data, never resolved arbitrarily.
- `slice_min(x, n = 5, ties = keep)` and `slice_max` keep all rows tied at
  the cutoff; `ties = drop` requires tie-breaking only when a tie crosses the
  cutoff. Use established order or `order_by` to distinguish the selected
  rows within that tie block; a proof that no tie crosses the cutoff suffices.
  A selected tie block need not have a deterministic internal sequence; output
  is sorted with ties unless the full output order is proved total. Optional
  selection values require a
  policy: `skip` excludes them, `keep` sorts them last as one tie block,
  `error` rejects them. Results are sorted by the selection order. `n` is a nonnegative Int.
- `slice_head`, `slice_min` and `slice_max` take `by =`, which applies the
  slice within each group and keeps every column. Missing group keys follow
  the same policy as grouped `mutate`. A grouped `slice_head` keeps the
  established order; a grouped `slice_min` or `slice_max` establishes none.
- `slice_sample(n = 5, seed = 1)` draws `n` different rows at random, or every
  row when there are fewer. With `by =` it draws from each group. It is a pure
  verb: it neither reads nor changes the stream of `set_seed`, so it works in
  any function. Every set of `n` rows is equally likely, and equal rows count
  separately. The rows drawn depend on the seed, the rows and columns of the
  table, and the locked package versions. They do not depend on the order in
  which the rows arrive, on the number of threads or on the execution engine.
  R and Python need not draw the same rows. The result has no order. `n` is a
  constant from 0, and `seed` one from 0 to 2147483647: written directly, bound
  to a name, or passed to a helper.
- Filtering, projection, renaming, row-preserving mutation and head slicing
  preserve established observation order. Removing or changing sort columns
  retains the sequence but not the claim it is sorted by their new values;
  the TransformIR retains the original order witness. Grouped mutation and
  operation-local sorting restore row alignment. Summaries, distinctness,
  joins, pivots, expansion and row binding return unordered rows.
