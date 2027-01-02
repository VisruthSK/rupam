A grouped count is summarised as an R integer and converted to a double once,
for the whole column, rather than once per group.

  $ cp ../../examples/penguins.csv .
  $ cat > counts.rp <<'RP'
  > penguins := read_csv(p"penguins.csv")
  > counts := penguins |> summarize(birds := n(), by = species)
  > RP
  $ rupam-dev code counts.rp | sed -n '/^counts <-/,/mutate/p'
  counts <- penguins |>
    summarise(birds = dplyr::n(), .by = all_of("species")) |>
    mutate(birds = as.numeric(birds))

Vectors of scalars are atomic R vectors with a typed NA for None, so ranges,
indexing, slices, sorting, deduplication and reductions are base R.

  $ cat > vectors.rp <<'RP'
  > xs := [3, 1, None, 2]
  > ys := 1..4
  > sorted := sort(xs)
  > kept := unique(xs)
  > second := ys[2]
  > rest := ys[2..]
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

A newtype leaves nothing behind in the generated code.

  $ cat > newtype.rp <<'RP'
  > type PatientId = new Int
  > ann := PatientId(5)
  > ben := PatientId(Int(ann) + 1)
  > padded := "{ann::03d}"
  > same := ann == ben
  > RP
  $ rupam-dev code newtype.rp | sed -n '/^ann <-/,/^same <-/p'
  ann <- 5
  ben <- ann + 1
  padded <- paste0(formatC(ann, format = "d", width = 3, flag = "0"))
  same <- ann == ben
  $ rupam-dev code --target python-polars newtype.rp | sed -n '/^ann = /,/^same = /p'
  ann = 5
  ben = ann + 1
  padded = format(ann, "03d")
  same = ann == ben

An enum value is its constructor name, and an ordered enum follows its declaration.
A helper that orders enums is written out where it is called.

  $ cat > enum.rp <<'RP'
  > type Size = | Low | Mid | High deriving (comparable)
  > sizes := [High, Low, Mid]
  > below(a, b) := a < b
  > small := below(sizes[1], Mid)
  > sorted := sort(sizes)
  > top := max(sizes)
  > RP
  $ rupam-dev code enum.rp | sed -n '/^sizes <-/,$p' | sed '/^# source map/,$d'
  sizes <- c("High", "Low", "Mid")
  below <- function(a, b) a < b
  small <- local({ argument_2 <- sizes[[1]]; local({ argument <- "Mid"; match(
    argument_2,
    c("Low", "Mid", "High")
  ) < match(argument, c("Low", "Mid", "High")) }) })
  sorted <- c("Low", "Mid", "High")[sort(
    match(sizes, c("Low", "Mid", "High")),
    na.last = TRUE
  )]
  top <- c("Low", "Mid", "High")[if (all(
    is.na(match(sizes, c("Low", "Mid", "High")))
  )) as.character(NA) else max(
    match(sizes, c("Low", "Mid", "High")),
    na.rm = TRUE
  )]
  
  $ rupam-dev code --target python-polars enum.rp | sed -n '/^sizes = /,$p' | sed '/^# source map/,$d'
  sizes = ["High", "Low", "Mid"]
  below = lambda a, b: a < b
  small = (lambda argument_2: (lambda argument: ["Low", "Mid", "High"].index(
      argument_2
  ) < ["Low", "Mid", "High"].index(argument))("Mid"))(sizes[0])
  sorted_ = sorted(sizes, key=["Low", "Mid", "High", None].index)
  top = max(sizes, key=["Low", "Mid", "High"].index, default=None)
  

Wrapping a column in place changes its type and leaves no step behind, and so
does assigning a column to itself.

  $ cat > wrapped.rp <<'RP'
  > type Name = new String
  > t := Table([{n = "a", x = 1}])
  > named := t |> mutate(n := Name(n))
  > plain := t |> mutate(x := x)
  > both := t |> mutate(n := Name(n)) |> mutate(y := x + 1)
  > RP
  $ rupam-dev code wrapped.rp | sed -n '/^named <-/,/^# source/p'
  named <- t_
  plain <- t_
  both <- t_ |>
    mutate(y = x + 1)
  
  # source map
  $ rupam-dev code --target python-polars wrapped.rp | sed -n '/^named = /,/^# source/p'
  named = t
  plain = t
  both = (
      t
      .with_columns((pl.col("x") + pl.lit(1, dtype=pl.Int64)).alias("y"))
  )
  
  # source map
