A grouped count is summarised as an R integer and converted to a double once,
for the whole column, rather than once per group.

  $ cp ../../examples/penguins.csv .
  $ cat > counts.rp <<'RP'
  > let penguins = read_csv("penguins.csv")
  > let counts = penguins |> summarize(birds = n(), by = species)
  > RP
  $ rupam-dev code counts.rp | sed -n '/^counts <-/,/mutate/p'
  counts <- penguins |>
    summarise(birds = dplyr::n(), .by = all_of("species")) |>
    mutate(birds = as.numeric(birds))

Vectors of scalars are atomic R vectors with a typed NA for None, so ranges,
indexing, slices, sorting, deduplication and reductions are base R.

  $ cat > vectors.rp <<'RP'
  > let xs = [3, 1, None, 2]
  > let ys = 1=..=4
  > let sorted = sort(xs)
  > let kept = unique(xs)
  > let second = ys[2]
  > let rest = ys[2=..]
  > let last = ys[end]
  > let total = sum(xs, missing = skip)
  > let doubled = map(ys, fn(v) => v * 2)
  > let fallback = coalesce(xs[3], 0)
  > let either = xs[3] > 0 or TRUE
  > let steps = seq(10, 1, -3)
  > RP
  $ rupam-dev code vectors.rp | sed -n '/^xs <-/,/^steps <-/p'
  xs <- c(3, 1, NA_real_, 2)
  ys <- as.numeric(1:4)
  sorted <- sort(xs, na.last = TRUE, method = "radix")
  kept <- unique(xs)
  second <- ys[[2]]
  rest <- ys[-1]
  last <- ys[[length(ys)]]
  total <- if (all(is.na(xs))) NA else sum(xs, na.rm = TRUE)
  doubled <- vapply(ys, function(v) v * 2, double(1))
  fallback <- if (is.na(xs[[3]])) 0 else xs[[3]]
  either <- xs[[3]] > 0 || TRUE
  steps <- seq(10, 1, by = -3)
