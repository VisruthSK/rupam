Joins use named keys, keep unmatched rows and reject colliding columns.

  $ cp ../../examples/orders.parquet ../../examples/data-dict.yaml .
  $ cat > join.rp <<'RP'
  > import contract p"data-dict.yaml" as shop
  > orders := load(shop.orders)
  > lefts := orders |> select(customer_id, cost)
  > rights := orders |> select(cost, region)
  > joined := lefts |> left_join(rights, by = cost, missing = skip, relationship = many_to_one) |> arrange(customer_id)
  > write_parquet(joined, p"joined.parquet")
  > RP
  $ rupam compile --target python-polars join.rp > join.py && python join.py && rupam-dev show joined.parquet
  customer_id: Int, cost: Float?, region: String?
  1 | None | None
  2 | 0.0 | South
  3 | 2.0 | North
  4 | 1.0 | South
  $ rupam compile --target r-dplyr join.rp > join.R && Rscript join.R && rupam-dev show joined.parquet
  customer_id: Int, cost: Float?, region: String?
  1 | None | None
  2 | 0.0 | South
  3 | 2.0 | North
  4 | 1.0 | South
  $ sed 's/select(cost, region)/select(cost, customer_id)/' join.rp > edited.rp && mv edited.rp join.rp
  $ rupam compile --target python-polars join.rp
  join.rp:5:11  join-collision
    Both tables have a column named customer_id
  [123]
