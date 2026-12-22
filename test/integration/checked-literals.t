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

Interpolation inserts the ISO date and raw regex, including in constant paths.

  $ rupam-dev eval 'day := d"0001-02-03"
  > pattern := r"^a"
  > ("Date {day}, pattern {pattern}", p"{day}/{pattern}", day, pattern)'
  reference
  ("Date 0001-02-03, pattern ^a", "0001-02-03/^a", d"0001-02-03", r"^a")

Year zero is a calendar date, outside Python's scalar range.

  $ printf 'd"0000-01-01"\n' > zero.rp
  $ rupam compile --target python-polars zero.rp
  dialect-capability
    Python scalar dates require a year from 1 to 9999
  [123]
  $ printf 'parse_date("0000-01-01", "YYYY-MM-DD")\n' > zero.rp
  $ rupam run --target r-dplyr zero.rp
  d"0000-01-01"
  $ rupam run --target python-polars zero.rp
  dialect-capability
    Python scalar dates require a year from 1 to 9999
  [123]
  $ printf 'parse_date("0000-02-30", "YYYY-MM-DD")\n' > invalid-date.rp
  $ rupam run --target python-polars invalid-date.rp
  None

The session reports the capability error without advancing the revision.

  $ cat <<'JSON' | rupam session --target python-polars
  > {"jsonrpc":"2.0","id":1,"method":"submit","params":{"revision":0,"source":"parse_date(\"0000-01-01\", \"YYYY-MM-DD\")"}}
  > {"jsonrpc":"2.0","id":2,"method":"submit","params":{"revision":0,"source":"1.0 / 3.0"}}
  > JSON
  {"jsonrpc":"2.0","id":1,"error":{"code":-32000,"message":"Python scalar dates require a year from 1 to 9999","data":{"category":"diagnostic","code":"dialect-capability","message":"Python scalar dates require a year from 1 to 9999"}}}
  {"jsonrpc":"2.0","id":2,"result":{"revision":1,"value":[{"kind":"value","value":"0.3333333333333333","type":"Float"}]}}

Column dates stay in the backend through interpolation.

  $ printf 'date\n0000-01-01\ninvalid\n' > dates.csv
  $ cat > dates.rp <<'RP'
  > dates := read_csv("dates.csv") |> mutate(day := parse_date(date, "YYYY-MM-DD"), label := "{day}") |> select(label)
  > RP
  $ rupam-dev eval "$(cat dates.rp)"
  reference
  label
  "0000-01-01"
  None
