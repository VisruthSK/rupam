A session prints what each check of `validate` found beside the result. The
exported script leaves the step out.

  $ touch .here
  $ cat > ages.rp <<EOF
  > t := Table([{age = 4}, {age = -1}, {age = None}])
  > checked := t |> validate(age > 0, age < 100, missing = skip, warn_above = 0.1)
  > EOF
  $ for target in python-polars r-tidypolars; do
  >   rupam repl --target $target < ages.rp > $target.txt
  > done
  $ cat python-polars.txt
  3 rows × 1 column
    age  Int?
  3 rows × 1 column
    age  Int?
  warning: age > 0 failed 1 of 2 rows (0.50), above 0.1; 1 unknown
  age < 100: 2 passed, 0 failed, 1 unknown
  $ diff python-polars.txt r-tidypolars.txt
  $ echo 't |> validate(age > 0, missing = skip, stop_above = 0.1)' >> ages.rp
  $ rupam repl --target python-polars < ages.rp 2>&1 >/dev/null
  validation-failed
    age > 0 failed 1 of 2 rows (0.50), above 0.1
  $ rupam compile --target r-dplyr ages.rp | tail -4
  invisible(requireNamespace("arrow", quietly = TRUE))
  t_ <- dplyr::as_tibble(list(age = c(4, -1, NA_real_)))
  checked <- t_
  print(as_tibble(t_))
