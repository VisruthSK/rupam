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

Dates, times, lookups and variants use what the host already has.

  $ cat > native.rp <<'EOF'
  > type Shape = | Dot | Box(width: Float)
  > day := d"2026-01-31"
  > at := t"09:30"
  > later := day + months(1)
  > "{day} {at}"
  > shape := Box(2.0)
  > match shape { Dot => 0.0, Box(width) => width }
  > rows := Table([{id = 1, x = 2}]) |> assert_key(id)
  > lookup(rows, id = 1)
  > EOF
  $ for target in python-polars r-dplyr; do rupam compile --target $target native.rp > native.out; grep -c rp_ native.out; grep -E 'offset_by|str_pad|nrow|Box' native.out; done

A variant inserted into text keeps the types of its fields.

  $ printf 'type Shape = | Dot | Box(width: Float)\nshape := Box(2.0)\n"{shape}"\n' > shown.rp
  $ for target in python-polars r-dplyr; do rupam compile --target $target shown.rp > shown.out; grep -cE 'rp_variant\(|shapes = ' shown.out; done
