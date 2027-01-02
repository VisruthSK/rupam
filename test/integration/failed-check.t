A check that fails on a new table leaves the table it came from usable.

  $ touch .here
  $ printf 'k\n1\n1\n' > keys.csv
  $ cat > keys.rp <<EOF
  > t := read_csv(p"keys.csv")
  > keyed := t |> assert_key(k)
  > t |> filter(k > 0)
  > EOF
  $ for target in python-polars r-tidypolars; do
  >   rupam repl --target $target < keys.rp > $target.txt 2>&1
  > done
  $ cat r-tidypolars.txt
  2 rows × 1 column
    k  Int
  not-a-key
    k is not a key: some rows repeat it
  2 rows × 1 column, unordered
         k
     <Int>
  1      1
  2      1
  $ diff python-polars.txt r-tidypolars.txt
