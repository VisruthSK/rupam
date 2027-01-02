The REPL previews the same table in both persistent workers.

  $ cp ../../examples/shop.rp ../../examples/orders.parquet ../../examples/data-dict.yaml .
  $ printf ':schema regional\n:preview regional\n:target r-tidypolars\n:preview regional\n:quit\n' | rupam repl --target python-polars shop.rp
  2 rows × 3 columns
    region        String
    transactions  Int
    total_margin  Float
  2 rows × 3 columns, ordered by (total_margin desc, region asc)
     region    transactions  total_margin
     <String>         <Int>       <Float>
  1  North                2         10.00
  2  South                1          5.00
  r-tidypolars
  2 rows × 3 columns, ordered by (total_margin desc, region asc)
     region    transactions  total_margin
     <String>         <Int>       <Float>
  1  North                2         10.00
  2  South                1          5.00

Both workers keep non-ASCII text intact in both directions.

  $ printf '"café ∑"\n:target r-dplyr\n"café ∑"\n:quit\n' | rupam repl --target python-polars
  "café ∑" : String
  dialect-capability
    r-dplyr is a compile target: sessions run on r-tidypolars or python-polars. rupam compile --target r-dplyr still writes its code
  "café ∑" : String

A worker whose setup fails reports the cause every time, not only the first.

  $ mkdir broken
  $ echo 'raise ModuleNotFoundError("No module named polars")' > broken/polars.py
  $ printf '1 + 1\n1 + 1\n' | (cd broken && rupam repl --target python-polars)
  host-failure
    No module named polars
  host-failure
    No module named polars
