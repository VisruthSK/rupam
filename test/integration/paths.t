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

Outside its project, a generated Python script stops with a plain error.

  $ outside=$(mktemp -d) && outside=$(cygpath -m "$outside" 2>/dev/null || echo "$outside")
  $ here=$(cygpath -m "$PWD" 2>/dev/null || pwd)
  $ (cd "$outside" && python "$here/project/analysis/report.py" 2>&1 | tail -n 1)
  FileNotFoundError: No rupam.toml in the working directory or any folder above it: run this script from inside its project

A program with no rupam.toml and no marker above it falls back to its own
folder, and Rupam names that folder.

  $ printf 'region,revenue\nNorth,1.5\n' > "$outside/sales.csv"
  $ printf 'sales := read_csv("sales.csv")\n' > "$outside/report.rp"
  $ rupam check "$outside/report.rp" 2>&1 | sed "s|$outside|TMP|g"
  note: no rupam.toml and no project marker such as .here or .git above TMP, so paths resolve against it. A generated script resolves them against the folder it runs from; add a .here file to TMP to fix the root.
  $ rm -r "$outside"

Without a project, the root is the nearest folder above the program with a
marker such as .here, pyproject.toml or .git. Rupam and the generated script
agree.

  $ mkdir -p loose/analysis
  $ touch loose/.here
  $ printf 'region,revenue\nNorth,1.5\n' > loose/sales.csv
  $ printf 'sales := read_csv("sales.csv")\nabsolute(p"a/../sales.csv") == absolute("sales.csv")\n' > loose/report.rp
  $ rupam lock --target python-polars loose/report.rp > /dev/null
  $ rupam run --target python-polars loose/report.rp
  TRUE
  $ printf 'sales := read_csv("sales.csv")\nwrite_parquet(sales, "mirror.parquet")\n' > loose/analysis/mirror.rp
  $ rupam lock --target python-polars loose/analysis/mirror.rp > /dev/null
  $ rupam run --target python-polars loose/analysis/mirror.rp && rupam-dev show loose/mirror.parquet && rm loose/mirror.parquet
  region: String, revenue: Float
  North | 1.5
  $ rupam compile --target python-polars loose/analysis/mirror.rp > loose/analysis/mirror.py
  $ (cd loose/analysis && python mirror.py) && rupam-dev show loose/mirror.parquet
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

Root components are preserved when resolving a path lexically, even on a
machine that does not name its own disks that way.

  $ cat > loose/roots.rp <<'RP'
  > absolute(p"C:/../data.csv")
  > absolute(p"//server/share/../data.csv")
  > absolute(p"/../data.csv")
  > RP
  $ for target in python-polars r-tidypolars r-dplyr; do rupam run --target "$target" loose/roots.rp; done
  "C:/data.csv"
  "//server/share/data.csv"
  "/data.csv"
  "C:/data.csv"
  "//server/share/data.csv"
  "/data.csv"
  "C:/data.csv"
  "//server/share/data.csv"
  "/data.csv"
