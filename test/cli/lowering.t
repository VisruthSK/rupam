A grouped count is summarised as an R integer and converted to integer64 once,
for the whole column, rather than once per group.

  $ cp ../../examples/penguins.csv .
  $ cat > counts.rp <<'RP'
  > let penguins = read_csv("penguins.csv")
  > let counts = penguins |> summarize(birds = n(), by = species)
  > RP
  $ rupam-dev code counts.rp | sed -n '/^counts <-/,/mutate/p'
  counts <- penguins |>
    summarise(birds = dplyr::n(), .by = all_of("species")) |>
    mutate(birds = bit64::as.integer64(birds))
