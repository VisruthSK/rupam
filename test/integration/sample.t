A sample is the same for every thread count and every order of the rows.

  $ cat > forward.rp <<'RP'
  > numbers := read_csv(p"numbers.csv", schema = {id: Int, g: Int, x: Int}) |> summarize(total := sum(x), rows := n(), by = (id, g))
  > drawn := numbers |> slice_sample(n = 2, by = g, seed = 11)
  > write_parquet(drawn |> assert_key(id) |> arrange(id), p"result.parquet")
  > RP
  $ awk 'BEGIN { print "id,g,x"; for (i = 1; i <= 20000; i++) print i "," i % 7 "," i * 3 }' > numbers.csv
  $ rupam lock --target python-polars forward.rp > /dev/null && rupam compile --target python-polars forward.rp > forward.py
  $ rupam lock --target r-tidypolars forward.rp > /dev/null && rupam compile --target r-tidypolars forward.rp > tidypolars.R
  $ rupam lock --target r-dplyr forward.rp > /dev/null && rupam compile --target r-dplyr forward.rp > dplyr.R
  $ draw() { "$@" && rupam-dev show result.parquet; }
  $ POLARS_MAX_THREADS=1 draw python forward.py > python-one
  $ POLARS_MAX_THREADS=4 draw python forward.py > python-four
  $ POLARS_MAX_THREADS=1 draw Rscript tidypolars.R > tidypolars-one
  $ POLARS_MAX_THREADS=4 draw Rscript tidypolars.R > tidypolars-four
  $ draw Rscript dplyr.R > dplyr
  $ awk 'BEGIN { print "id,g,x"; for (i = 20000; i >= 1; i--) print i "," i % 7 "," i * 3 }' > numbers.csv
  $ POLARS_MAX_THREADS=4 draw python forward.py | cmp - python-one
  $ POLARS_MAX_THREADS=4 draw Rscript tidypolars.R | cmp - tidypolars-one
  $ draw Rscript dplyr.R | cmp - dplyr
  $ cmp python-one python-four
  $ cmp tidypolars-one tidypolars-four
  $ wc -l < python-one | tr -d ' '
  15
  $ wc -l < tidypolars-one | tr -d ' '
  15
  $ wc -l < dplyr | tr -d ' '
  15

Sampling does not change R's own random stream.

  $ (echo 'set.seed(5)'; cat dplyr.R; echo 'cat(runif(1), "\n")') > after.R
  $ Rscript -e 'set.seed(5); cat(runif(1), "\n")' > expected
  $ Rscript after.R | cmp - expected
