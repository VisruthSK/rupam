A grouped count is summarised as an R integer and converted to a double once,
for the whole column, rather than once per group.

  $ cp ../../examples/penguins.csv .
  $ cat > counts.rp <<'RP'
  > penguins := read_csv("penguins.csv")
  > counts := penguins |> summarize(birds = n(), by = species)
  > RP
  $ rupam-dev code counts.rp | sed -n '/^counts <-/,/mutate/p'
  counts <- penguins |>
    summarise(birds = dplyr::n(), .by = all_of("species")) |>
    mutate(birds = as.numeric(birds))

Vectors of scalars are atomic R vectors with a typed NA for None, so ranges,
indexing, slices, sorting, deduplication and reductions are base R.

  $ cat > vectors.rp <<'RP'
  > xs := [3, 1, None, 2]
  > ys := 1=..=4
  > sorted := sort(xs)
  > kept := unique(xs)
  > second := ys[2]
  > rest := ys[2=..]
  > last := ys[end]
  > total := sum(xs, missing = skip)
  > doubled := map(ys, fn(v) v * 2)
  > fallback := coalesce(xs[3], 0)
  > either := xs[3] > 0 or TRUE
  > steps := seq(10, 1, -3)
  > RP
  $ rupam-dev code vectors.rp | sed -n '/^xs <-/,/^steps <-/p'
  xs <- c(3, 1, NA_real_, 2)
  ys <- as.numeric(1:4)
  sorted <- sort(xs, na.last = TRUE, method = "radix")
  kept <- unique(xs)
  second <- ys[[2]]
  rest <- ys[-1]
  last <- ys[[length(ys)]]
  total <- if (all(is.na(xs))) NA_real_ else sum(xs, na.rm = TRUE)
  doubled <- vapply(ys, function(v) v * 2, double(1))
  fallback <- if (is.na(xs[[3]])) 0 else xs[[3]]
  either <- xs[[3]] > 0 || TRUE
  steps <- seq(10, 1, by = -3)
