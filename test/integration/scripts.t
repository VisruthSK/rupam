A compiled script prints values with the print of its own language.

  $ cat > values.rp <<'EOF'
  > x := 2.5
  > y := x * 2.0
  > y
  > "text"
  > y > 1.0
  > EOF
  $ for target in python-polars r-dplyr; do rupam compile --target $target values.rp | grep -E 'rp_|print|cat\('; done
  print(y)
  print("text")
  print(y > 1.0)
  print(y)
  print("text")
  print(y > 1)

A summary gets a temporary name only when a later one still reads the original column.

  $ cat > summary.rp <<'EOF'
  > rows := Table([{g = 1, x = 1.0}])
  > plain := rows |> summarize(x := mean(x), by = g)
  > reread := rows |> summarize(x := mean(x), total := sum($x), by = g)
  > EOF
  $ rupam compile --target r-dplyr summary.rp | grep -A6 -E '^(plain|reread)'
  plain <- rows |>
    summarise(
      x = if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE),
      .by = all_of("g")
    )
  reread <- rows |>
    summarise(
      x_ = if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE),
      total = if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE),
      .by = all_of("g")
    ) |>
    rename(x = x_)

`rupam run` prints in Rupam's format on every target.

  $ printf '9007199254740991\n2.0 / 3.0\nTRUE\n"text"\n' > shown.rp
  $ for target in python-polars r-dplyr r-tidypolars; do rupam run --target $target shown.rp; done
  9007199254740991
  0.6667
  TRUE
  "text"
  9007199254740991
  0.6667
  TRUE
  "text"
  9007199254740991
  0.6667
  TRUE
  "text"
