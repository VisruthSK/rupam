Restricted columns and values derived from them never reach an output.

  $ cp ../../examples/orders.parquet .
  $ sed 's/- name: cost/- name: cost\n        display: restricted/' ../../examples/data-dict.yaml > data-dict.yaml
  $ cat > sorted.rp <<'RP'
  > import contract p"data-dict.yaml" as shop
  > sorted := load(shop.orders) |> select(cost, region) |> arrange(desc(region))
  > RP
  $ printf '%s\n' '{"jsonrpc":"2.0","id":1,"method":"preview","params":{"source":"sorted","offset":0,"limit":1}}' | rupam session --target python-polars sorted.rp
  {"jsonrpc":"2.0","id":1,"result":{"revision":1,"value":{"total":4,"offset":0,"ordering":[{"column":"region","direction":"desc"}],"columns":[{"name":"region","type":"String","cells":["South"]}]}}}
  $ cat > counts.rp <<'RP'
  > import contract p"data-dict.yaml" as shop
  > checked := load(shop.orders) |> validate(cost > 0, missing = skip)
  > RP
  $ rupam repl --target python-polars < counts.rp | tail -1
  cost > 0: 2 passed, 1 failed, 1 unknown
  $ cat > private.rp <<'RP'
  > import contract p"data-dict.yaml" as shop
  > orders := load(shop.orders) |> mutate(discount := cost * 0.5)
  > write_parquet(orders, p"result.parquet")
  > RP
  $ rupam compile --target python-polars private.rp > private.py && python private.py && rupam-dev show result.parquet
  customer_id: Int, region: String, revenue: Float
  1 | North | 3.0
  2 | South | 5.0
  3 | North | 9.0
  4 | South | 0.0
  $ rupam compile --target r-dplyr private.rp > private.R && Rscript private.R && rupam-dev show result.parquet
  customer_id: Int, region: String, revenue: Float
  1 | North | 3.0
  2 | South | 5.0
  3 | North | 9.0
  4 | South | 0.0
  $ cat > pulled.rp <<'RP'
  > import contract p"data-dict.yaml" as shop
  > load(shop.orders) |> arrange(customer_id) |> pull(cost)
  > RP
  $ rupam check pulled.rp
  pulled.rp:2:1  restricted-output
    cost is restricted, so its values cannot be shown
  [123]
