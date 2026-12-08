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
  $ for target in python-polars r-dplyr; do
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
  $ printf 'let wide = read_csv("wide.csv")\n' > wide.rp
  $ rupam check wide.rp
  wide.rp:1:12  int-range
    Column id holds whole numbers outside the Int range -9_007_199_254_740_991 to 9_007_199_254_740_991
  [123]
