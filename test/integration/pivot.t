Grouped windows and a pivot round trip agree across dialects.

  $ touch .here
  $ cp ../../examples/orders.parquet ../../examples/data-dict.yaml .
  $ cat > pivot.rp <<'RP'
  > import contract "data-dict.yaml" as shop
  > t := load(shop.orders) |> mutate(center := revenue - mean(revenue), by = region)
  > tall := t |> select(customer_id, revenue, center) |> pivot_longer(cols = (revenue, center), names_to := metric, values_to := reading)
  > wide := tall |> pivot_wider(names_from = metric, values_from = reading, levels = [revenue, center]) |> rename(centered := center) |> arrange(customer_id)
  > write_parquet(wide, "result.parquet")
  > RP
  $ rupam compile --target python-polars pivot.rp > pivot.py && python pivot.py && rupam-dev show result.parquet
  customer_id: Int, revenue: Float, centered: Float
  1 | 3.0 | -3.0
  2 | 5.0 | 2.5
  3 | 9.0 | 3.0
  4 | 0.0 | -2.5
  $ rupam compile --target r-dplyr pivot.rp > pivot.R && Rscript pivot.R && rupam-dev show result.parquet
  customer_id: Int, revenue: Float, centered: Float
  1 | 3.0 | -3.0
  2 | 5.0 | 2.5
  3 | 9.0 | 3.0
  4 | 0.0 | -2.5
