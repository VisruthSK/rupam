A path resolves against the directory holding rupam.toml: in `rupam run`
from any directory, and in a generated script run inside the project.

  $ mkdir -p project/analysis project/data elsewhere
  $ touch project/rupam.toml
  $ printf 'region,revenue\nNorth,1.5\nSouth,2.5\n' > project/data/sales.csv
  $ cat > project/analysis/report.rp <<'RP'
  > name := "sales"
  > sales := read_csv(p"data/{name}.csv")
  > write_parquet(sales |> filter(revenue > 2.0), "data/high.parquet")
  > RP
  $ cd elsewhere
  $ for target in python-polars r-tidypolars r-dplyr; do
  >   rupam lock --target $target ../project/analysis/report.rp > /dev/null &&
  >   rupam run --target $target ../project/analysis/report.rp > /dev/null &&
  >   rupam-dev show ../project/data/high.parquet && rm ../project/data/high.parquet
  > done
  region: String, revenue: Float
  South | 2.5
  region: String, revenue: Float
  South | 2.5
  region: String, revenue: Float
  South | 2.5
  $ grep -m 1 data/ ../project/rupam.lock
            "path": "data/sales.csv",
  $ rupam compile --target python-polars ../project/analysis/report.rp > ../project/analysis/report.py
  $ rupam compile --target r-dplyr ../project/analysis/report.rp > ../project/analysis/report.R
  $ cd ../project/analysis
  $ python report.py && rupam-dev show ../data/high.parquet && rm ../data/high.parquet
  region: String, revenue: Float
  South | 2.5
  $ Rscript report.R 2> /dev/null && rupam-dev show ../data/high.parquet
  region: String, revenue: Float
  South | 2.5
  $ cd ../..

Without a project, the root is the folder here::here() would find: the nearest
one above the program with a marker such as .here or .git. Rupam and the
generated script agree.

  $ mkdir -p loose/analysis
  $ touch loose/.here
  $ printf 'region,revenue\nNorth,1.5\n' > loose/sales.csv
  $ printf 'sales := read_csv("sales.csv")\nabsolute(p"a/../sales.csv") == absolute("sales.csv")\n' > loose/report.rp
  $ rupam lock --target python-polars loose/report.rp > /dev/null
  $ rupam run --target python-polars loose/report.rp
  TRUE
  $ printf 'sales := read_csv("sales.csv")\nwrite_parquet(sales, "copy.parquet")\n' > loose/analysis/copy.rp
  $ rupam lock --target python-polars loose/analysis/copy.rp > /dev/null
  $ rupam run --target python-polars loose/analysis/copy.rp && rupam-dev show loose/copy.parquet && rm loose/copy.parquet
  region: String, revenue: Float
  North | 1.5
  $ rupam compile --target python-polars loose/analysis/copy.rp > loose/analysis/copy.py
  $ (cd loose/analysis && python copy.py) && rupam-dev show loose/copy.parquet
  region: String, revenue: Float
  North | 1.5

A missing input names the path as written, where it resolved and the closest
existing name.

  $ printf 'sales := read_csv(p"sale.csv")\n' > loose/missing.rp
  $ rupam check loose/missing.rp > missing.out 2>&1
  [123]
  $ sed "s|$(cygpath -m "$PWD" 2>/dev/null || pwd)|ROOT|g" missing.out
  loose/missing.rp:1:10  unreadable-input
    No file sale.csv: it resolves to ROOT/loose/sale.csv under the project root ROOT/loose; the closest existing name is sales.csv
