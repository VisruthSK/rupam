CSV and Parquet sources without a contract keep exact integers and read NaN
as missing, in both dialects.

  $ printf 'id,site,value\n9007199254740991,North,2.5\n2,North,\n3,South,4.0\n' > visits.csv
  $ python -c "import polars as pl; pl.DataFrame({'id': [9007199254740991, 2], 'score': [float('nan'), 1.5]}).write_parquet('scores.parquet')"
  $ cat > files.rp <<'RP'
  > let visits = read_csv("visits.csv")
  > let scores = read_parquet("scores.parquet")
  > write_parquet(visits |> select(id, site), "ids.parquet")
  > write_parquet(scores, "scores_out.parquet")
  > RP
  $ for target in python-polars r-dplyr r-tidypolars; do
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
  id: Int, site: String
  2 | North
  3 | South
  9007199254740991 | North
  id: Int, score: Float?
  9007199254740991 | None
  2 | 1.5

An integer column holding a value outside the Int range is not read as Int.

  $ printf 'id\n9007199254740992\n' > wide.csv
  $ printf 'let wide = read_csv("wide.csv")\n' > wide.rp
  $ rupam check wide.rp
  wide.rp:1:12  int-range
    Column id holds whole numbers outside the Int range -9_007_199_254_740_991 to 9_007_199_254_740_991; read it as text with schema = {id: String}
  [123]

Declaring the column String reads it as text in both dialects, keeping
leading zeros, in the order the schema gives.

  $ printf 'id,code,score\n9007199254740993,007,1.5\n2,010,\n' > ids.csv
  $ python -c "import polars as pl; pl.DataFrame({'id': [9007199254740993, 2]}).write_parquet('ids_in.parquet')"
  $ cat > ids.rp <<'RP'
  > let ids = read_csv("ids.csv", schema = {code: String, id: String, score: Float?})
  > let keys = read_parquet("ids_in.parquet", schema = {id: String})
  > write_parquet(ids, "ids_out.parquet")
  > write_parquet(keys, "keys_out.parquet")
  > RP
  $ for target in python-polars r-dplyr; do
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
  >   '{id: String, id: String, code: String, score: Float?}' '{id: String, code: Int in 0=..=5, score: Float?}' \
  >   '{id: String, code: [String], score: Float?}' '{id: String, code: String, score: Int?}'; do
  >   printf 'let ids = read_csv("ids.csv", schema = %s)\n' "$schema" > bad.rp
  >   rupam check bad.rp
  > done
  bad.rp:1:11  int-range
    Column id holds whole numbers outside the Int range -9_007_199_254_740_991 to 9_007_199_254_740_991; read it as text with schema = {id: String}
  bad.rp:1:11  type-mismatch
    Column score has missing values; declare it score: Float?
  bad.rp:1:11  wrong-arguments
    The file has column score, which the schema does not declare
  bad.rp:1:11  unknown-column
    The file has no column extra
  bad.rp:1:11  duplicate-name
    The schema declares column id twice
  bad.rp:1:11  wrong-arguments
    Schema column code cannot be refined
  bad.rp:1:11  wrong-arguments
    Schema column code must be Int, Float, Bool, String or Date, optionally with ?
  bad.rp:1:11  type-mismatch
    Column score is Float in the file, not Int
  [123]

In CSV any column may be read as text, and integers as Float.

  $ printf 'let ids = read_csv("ids.csv", schema = {id: Float, code: String, score: String?})\nids\n' > text.rp
  $ rupam check text.rp
