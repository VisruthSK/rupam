Pattern types are checked before any backend sees them.

  $ printf 'str_detect("abc", 42)\n' > invalid.rp
  $ rupam check invalid.rp
  invalid.rp:1:19  type-mismatch
    str_detect needs a Regex or a constant String
  [123]

The differential runner also executes the compile-only target.

  $ rupam-dev eval '(str_detect("x", r""), str_detect("", r"(?:)"))'
  reference
  (TRUE, TRUE)

Evaluating a table never takes ownership of a caller's output file.

  $ printf 'kept\n' > rupam-script-result-0.parquet
  $ printf 'id\n1\n' > input.csv
  $ rupam-dev eval 'rows := read_csv(p"input.csv")'
  reference
  id
  1
  $ cat rupam-script-result-0.parquet
  kept

Project discovery takes precedence over a closer marker in every evaluator.

  $ mkdir -p example/nested
  $ touch example/rupam.toml example/nested/.here
  $ printf 'id\n2\n' > example/input.csv
  $ printf 'id\n3\n' > example/nested/input.csv
  $ (cd example/nested && rupam-dev eval 'rows := read_csv(p"input.csv")')
  reference
  id
  2
  $ (cd example/nested && rupam-dev eval 'absolute(p"input.csv") == absolute(p"nested/../input.csv")')
  reference
  TRUE

Interpolation inserts the ISO date and raw regex, including in constant paths.

  $ rupam-dev eval 'day := d"0001-02-03"
  > pattern := r"^a"
  > ("Date {day}, pattern {pattern}", p"{day}/{pattern}", day, pattern)'
  reference
  ("Date 0001-02-03, pattern ^a", "0001-02-03/^a", d"0001-02-03", r"^a")

The same helper uses each argument's concrete interpolation rules.

  $ rupam-dev eval 'render(x) := "{x}"
  > (render("hi"), render(r"^a"), render(d"2026-03-14"), render(t"11:22"))'
  reference
  ("hi", "^a", "2026-03-14", "11:22:00")

Dates are limited to the years Python scalars can hold.

  $ printf 'd"0000-01-01"\n' > zero.rp
  $ rupam compile --target python-polars zero.rp
  zero.rp:1:1  syntax-error
    Invalid date 0000-01-01; write d"YYYY-MM-DD" from 0001-01-01 to 9999-12-31
  [123]
  $ printf 'parse_date("0000-01-01", "YYYY-MM-DD")\n' > zero.rp
  $ rupam run --target r-dplyr zero.rp
  zero.rp:1:12  dialect-capability
    0000-01-01 is outside 0001-01-01 to 9999-12-31
  [123]
  $ rupam run --target python-polars zero.rp
  zero.rp:1:12  dialect-capability
    0000-01-01 is outside 0001-01-01 to 9999-12-31
  [123]
  $ printf 'parse_date("0000-02-30", "YYYY-MM-DD")\n' > invalid-date.rp
  $ rupam run --target python-polars invalid-date.rp
  invalid-date.rp:1:12  parse-failure
    "0000-02-30" is not a date written YYYY-MM-DD
  [123]

The session checks the date range. A compiled script leaves it to Python.

  $ for expr in 'd\"0001-01-01\" - days(1)' 'd\"9999-12-31\" + days(1)' 'd\"2026-03-14\" + months(9999999)'; do
  >   printf '{"jsonrpc":"2.0","id":1,"method":"submit","params":{"revision":0,"source":"%s"}}\n' "$expr" | rupam session --target python-polars | grep -o '"code":"[^"]*"'
  > done
  "code":"dialect-capability"
  "code":"dialect-capability"
  "code":"dialect-capability"
  $ printf 'start := d"2026-01-31"\nafter := start + days(3)\nbefore := start - days(3)\n' > shift.rp
  $ rupam compile --target python-polars shift.rp | grep -E 'rp_|start'
  start = datetime.date(2026, 1, 31)
  after = start + datetime.timedelta(days=3)
  before = start - datetime.timedelta(days=3)

The session reports the capability error without advancing the revision.

  $ cat <<'JSON' | rupam session --target python-polars
  > {"jsonrpc":"2.0","id":1,"method":"submit","params":{"revision":0,"source":"parse_date(\"0000-01-01\", \"YYYY-MM-DD\")"}}
  > {"jsonrpc":"2.0","id":2,"method":"submit","params":{"revision":0,"source":"1.0 / 3.0"}}
  > JSON
  {"jsonrpc":"2.0","id":1,"error":{"code":-32000,"message":"0000-01-01 is outside 0001-01-01 to 9999-12-31","data":{"category":"diagnostic","code":"dialect-capability","message":"0000-01-01 is outside 0001-01-01 to 9999-12-31","span":{"start":{"line":1,"column":12},"end":{"line":1,"column":24}}}}}
  {"jsonrpc":"2.0","id":2,"result":{"revision":1,"value":[{"kind":"value","value":"0.3333333333333333","type":"Float"}]}}

Column dates stay in the backend through interpolation.

  $ printf 'date\n0000-01-01\ninvalid\n' > dates.csv
  $ for target in r-tidypolars python-polars; do
  >   for change in 'parse_date(date, \"YYYY-MM-DD\")' 'd\"9999-12-31\" + days(str_length(date))' 'd\"0001-01-01\" - months(str_length(date))'; do
  >     printf '{"jsonrpc":"2.0","id":1,"method":"submit","params":{"revision":0,"source":"dates := read_csv(\\"dates.csv\\") |> mutate(day := %s)"}}\n' "$change" | rupam session --target $target | grep -o '"code":"[^"]*"'
  >   done
  > done
  "code":"parse-failure"
  "code":"dialect-capability"
  "code":"dialect-capability"
  "code":"parse-failure"
  "code":"dialect-capability"
  "code":"dialect-capability"
  $ printf 'date\ninvalid\n' > dates.csv
  $ for target in r-tidypolars python-polars; do
  >   printf '{"jsonrpc":"2.0","id":1,"method":"submit","params":{"revision":0,"source":"dates := read_csv(\\"dates.csv\\") |> mutate(day := parse_date(date, \\"YYYY-MM-DD\\"))"}}\n' | rupam session --target $target | grep -o '"code":"[^"]*"'
  > done
  "code":"parse-failure"
  "code":"parse-failure"
  $ printf 'date\n0001-01-01\ninvalid\n' > dates.csv
  $ cat > dates.rp <<'RP'
  > dates := read_csv(p"dates.csv") |> mutate(day := parse_date_or_none(date, "YYYY-MM-DD"), label := "{day}") |> select(label)
  > RP
  $ rupam-dev eval "$(cat dates.rp)"
  reference
  label
  "0001-01-01"
  None
