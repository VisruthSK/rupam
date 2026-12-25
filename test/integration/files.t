CSV and Parquet sources without a contract keep exact integers and read NaN
as missing, in both dialects.

  $ printf 'id,site,value\n9007199254740991,North,2.5\n2,North,\n3,South,4.0\n' > visits.csv
  $ python -c "import polars as pl; pl.DataFrame({'id': [9007199254740991, 2], 'score': [float('nan'), 1.5]}).write_parquet('scores.parquet')"
  $ cat > files.rp <<'RP'
  > visits := read_csv("visits.csv")
  > scores := read_parquet("scores.parquet")
  > write_parquet(visits |> select(id, site), "ids.parquet")
  > write_parquet(scores, "scores_out.parquet")
  > RP
  $ for target in python-polars r-tidypolars; do
  >   rupam lock --target $target files.rp > /dev/null && rupam run --target $target files.rp > /dev/null &&
  >   rupam-dev show ids.parquet id && rupam-dev show scores_out.parquet
  > done
  id: Int, site: String
  2 | North
  3 | South
  9007199254740991 | North
  id: Int, score: Float?
  9007199254740991 | None
  2 | 1.5
  id: Int, site: String
  2 | North
  3 | South
  9007199254740991 | North
  id: Int, score: Float?
  9007199254740991 | None
  2 | 1.5

An integer column holding a value outside the Int range is not read as Int.

  $ printf 'id\n9007199254740992\n' > wide.csv
  $ printf 'wide := read_csv("wide.csv")\n' > wide.rp
  $ rupam check wide.rp
  wide.rp:1:9  int-range
    Column id holds whole numbers outside the Int range -9_007_199_254_740_991 to 9_007_199_254_740_991; read it as text with schema = {id: String}
  [123]

Declaring the column String reads it as text in both dialects, keeping
leading zeros, in the order the schema gives.

  $ printf 'id,code,score\n9007199254740993,007,1.5\n2,010,\n' > ids.csv
  $ python -c "import polars as pl; pl.DataFrame({'id': [9007199254740993, 2]}).write_parquet('ids_in.parquet')"
  $ cat > ids.rp <<'RP'
  > ids := read_csv("ids.csv", schema = {code: String, id: String, score: Float?})
  > keys := read_parquet("ids_in.parquet", schema = {id: String})
  > write_parquet(ids, "ids_out.parquet")
  > write_parquet(keys, "keys_out.parquet")
  > RP
  $ for target in python-polars r-tidypolars; do
  >   rupam lock --target $target ids.rp > /dev/null && rupam run --target $target ids.rp > /dev/null &&
  >   rupam-dev show ids_out.parquet && rupam-dev show keys_out.parquet
  > done
  code: String, id: String, score: Float?
  007 | 9007199254740993 | 1.5
  010 | 2 | None
  id: String
  9007199254740993
  2
  code: String, id: String, score: Float?
  007 | 9007199254740993 | 1.5
  010 | 2 | None
  id: String
  9007199254740993
  2

A schema names each column of the file once, with a plain column type.

  $ for schema in '{id: Int, code: String, score: Float?}' '{id: String, code: String, score: Float}' \
  >   '{id: String, code: String}' '{id: String, code: String, score: Float?, extra: Int}' \
  >   '{id: String, id: String, code: String, score: Float?}' '{id: String, code: Int in 0..5, score: Float?}' \
  >   '{id: String, code: [String], score: Float?}' '{id: String, code: String, score: Int?}'; do
  >   printf 'ids := read_csv("ids.csv", schema = %s)\n' "$schema" > bad.rp
  >   rupam check bad.rp
  > done
  bad.rp:1:8  int-range
    Column id holds whole numbers outside the Int range -9_007_199_254_740_991 to 9_007_199_254_740_991; read it as text with schema = {id: String}
  bad.rp:1:8  type-mismatch
    Column score has missing values; declare it score: Float?
  bad.rp:1:8  wrong-arguments
    The file has column score, which the schema does not declare
  bad.rp:1:8  unknown-column
    The file has no column extra
  bad.rp:1:8  duplicate-name
    The schema declares column id twice
  bad.rp:1:8  wrong-arguments
    Schema column code cannot be refined
  bad.rp:1:8  wrong-arguments
    Schema column code must be Int, Float, Bool, String, Date or Time, or an enum or newtype, optionally with ?
  bad.rp:1:8  type-mismatch
    Column score is Float in the file, not Int
  [123]

In CSV any column may be read as text, and integers as Float.

  $ printf 'ids := read_csv("ids.csv", schema = {id: Float, code: String, score: String?})\nids\n' > text.rp
  $ rupam check text.rp

An enum with stored values is written as those values, and an enum without them
as a dictionary of its names. Both read back as the same enums.

  $ printf 'id,size,smoker\n1,Mid,9\n2,Low,0\n3,,9\n' > people.csv
  $ cat > people.rp <<'RP'
  > type Size = | Low | Mid | High
  > type Smoker = | Never = 0 | Current = 9
  > people := read_csv("people.csv", schema = {id: Int, size: Size?, smoker: Smoker})
  > write_parquet(people, "people.parquet")
  > RP
  $ cat > again.rp <<'RP'
  > type Size = | Low | Mid | High
  > type Smoker = | Never = 0 | Current = 9
  > again := read_parquet("people.parquet", schema = {id: Int, size: Size?, smoker: Smoker}) |> arrange(desc(size), id)
  > write_parquet(again, "again.parquet")
  > RP
  $ for target in python-polars r-tidypolars; do
  >   rupam lock --target $target people.rp > /dev/null && rupam run --target $target people.rp > /dev/null &&
  >   rupam lock --target $target again.rp > /dev/null && rupam run --target $target again.rp > /dev/null &&
  >   rupam-dev show people.parquet && rupam-dev show again.parquet
  > done
  id: Int, size: String?, smoker: Int
  1 | Mid | 9
  2 | Low | 0
  3 | None | 9
  id: Int, size: String?, smoker: Int
  1 | Mid | 9
  2 | Low | 0
  3 | None | 9
  id: Int, size: String?, smoker: Int
  1 | Mid | 9
  2 | Low | 0
  3 | None | 9
  id: Int, size: String?, smoker: Int
  1 | Mid | 9
  2 | Low | 0
  3 | None | 9
  $ rupam lock --target r-dplyr people.rp > /dev/null && rupam compile --target r-dplyr people.rp > people.R && Rscript people.R > /dev/null
  $ rupam lock --target r-dplyr again.rp > /dev/null && rupam compile --target r-dplyr again.rp > again.R && Rscript again.R > /dev/null
  $ rupam-dev show people.parquet && rupam-dev show again.parquet
  id: Int, size: String?, smoker: Int
  1 | Mid | 9
  2 | Low | 0
  3 | None | 9
  id: Int, size: String?, smoker: Int
  1 | Mid | 9
  2 | Low | 0
  3 | None | 9
  $ sed -n '/^people/,$p' people.R
  people <- arrow::read_csv_arrow(
    file.path(rp_root, "people.csv"),
    schema = arrow::schema(
      id = arrow::int64(),
      size = arrow::utf8(),
      smoker = arrow::int64()
    ),
    skip = 1,
    na = "",
    skip_empty_rows = FALSE,
    as_data_frame = FALSE
  ) |>
    mutate(id = as.numeric(id), smoker = as.numeric(smoker)) |>
    collect() |>
    mutate(size = factor(size, levels = c("Low", "Mid", "High"), ordered = TRUE)) |>
    mutate(
      smoker = factor(
        smoker,
        levels = c(0, 9),
        labels = c("Never", "Current"),
        ordered = TRUE
      )
    )
  people |>
    mutate(smoker = dplyr::if_else(smoker == "Never", 0, 9)) |>
    arrow::arrow_table() |>
    mutate(id = cast(id, arrow::int64()), smoker = cast(smoker, arrow::int64())) |>
    arrow::write_parquet(file.path(rp_root, "people.parquet"))
