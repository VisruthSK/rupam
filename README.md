# rupam

rupam is a small typed language for data analysis. You write a pipeline once,
check it against a [data-dict](https://data-dict.tidyverse.org/) contract,
explore it in a REPL, and compile it to a plain R (dplyr) or Python (Polars)
script that runs without rupam installed. R scripts run their dplyr verbs on
Polars through tidypolars by default, or on data frames.

```text
import contract "data-dict.yaml" as shop

standardize(x) := (x - mean(x)) / sd(x)

regional :=
  load(shop.orders) |>
  filter(revenue > 0.0) |>
  mutate(margin := revenue - coalesce(cost, 0.0), z := standardize(margin)) |>
  summarize(transactions := n(), total := sum(margin), by = region) |>
  arrange(desc(total), region)

write_parquet(regional, "regional.parquet")
```

The checker knows `cost` may be missing, so `margin` needs the `coalesce`,
and `sd` can be undefined, so `z` comes out as `Float?`. A filter on
`cost > 0.0` has to say what happens to rows where `cost` is missing:
`filter(cost > 0.0, missing = skip)`.

## Install

Download the archive for your system from the
[releases page](https://github.com/VisruthSK/rupam/releases), unpack it and
put `rupam` (or `rupam.exe`) on your PATH. Builds exist for Linux and macOS
on x86-64 and ARM, and for Windows on x86-64. The binary is self-contained:
it embeds [DuckDB](https://duckdb.org) 2.0, which rupam uses to read Parquet,
CSV and TSV files.

The REPL, previews and `rupam run` execute the generated code, so they need
the target language installed, plus the data-dict CLI for contract
validation. The REPL runs on `r-tidypolars` or `python-polars`. Use `r-dplyr`
to generate plain dplyr code: `compile`, `run` and `lock` accept it. The
`python-polars` dialect needs `polars` and `data-dict`. The `r-dplyr` dialect
needs `dplyr`, `tidyr`, `lubridate`, `jsonlite`, `arrow` and `tzdb`. The
`r-tidypolars` dialect needs those and `polars` and `tidypolars`, which
install from [R-multiverse](https://community.r-multiverse.org).

### From source

You need OCaml 5.4 or later, opam, a C compiler, `curl` and `tar`.

```sh
scripts/fetch-deps            # pinned, checksummed DuckDB and nanoarrow
opam install --deps-only --with-test --with-dev-setup ./rupam.opam.locked ./rupam-dev.opam.locked
opam pin add rupam .
```

## Projects

A project is a directory with a `rupam.toml`:

```toml
[target]
dialect = "r-tidypolars"  # or "r-dplyr" or "python-polars"

[check]
strict = true             # the default; false allows target-specific code
```

Commands that execute or compile take the dialect from `--target` or from
`rupam.toml`. A `rupam.toml` may name only the language instead:
`language = "r"` means `r-tidypolars` and `language = "python"` means
`python-polars`. Previews run the same target program that
`rupam compile` writes, so what you see in the REPL is what the target program
produces. In strict mode a program is portable, and every dialect must give
the same result or refuse to compile.

If the project directory holds a `pyproject.toml` or `uv.lock`, Python runs
through `uv run`. If it holds a `renv.lock`, R loads that renv library first.
Previews and runs then use exactly the packages the project pins.

## Use

```sh
rupam repl                               # REPL
rupam repl examples/shop.rp              # REPL with a program loaded
rupam lock examples/penguins.rp          # validate inputs and record them in rupam.lock
rupam run examples/shop.rp               # compile and execute
rupam compile examples/shop.rp           # print the target program
rupam compile examples/shop.rp -o shop.R # target program plus manifest and source map
rupam fmt examples/shop.rp
```

Without a `rupam.toml`, each of these takes `--target r-tidypolars` or
`--target python-polars`, and every command except `repl` also takes
`--target r-dplyr`. `compile -o` also writes a JSON manifest (dependencies,
validation steps, fidelity notes) and a source map back to the `.rp` file.
`rupam --help` lists every command.

## Documentation

- [Language](docs/language.md): values, functions, types, records, variants and pattern matching
- [Tables](docs/tables.md): contracts, the table verbs, missing values and how code is generated
- [REPL](docs/repl.md): commands, completion and inspecting unfinished pipelines
- [B2T2 datasheet](docs/b2t2.md): coverage of the Brown table-types benchmark
- [Specification](docs/spec/README.md): the design rupam is built towards
- [Roadmap](docs/roadmap.md): the order of work from here to the specification

## Development

```sh
dune build @default @runtest      # parser, inference, evaluator, elaboration
dune fmt                      # ocamlformat 0.29.0, Jane Street profile
uv run python -m unittest discover -s test   # runs the generated R and Python
```

CI runs the same three steps on every push and pull request.

## License

Copyright (C) 2026 Visruth Srimath Kandali.

rupam is free software: you can redistribute it and/or modify it under the
terms of the GNU General Public License as published by the Free Software
Foundation, either version 3 of the License, or (at your option) any later
version. See [LICENSE](LICENSE).

Scripts that rupam generates are yours. The
[output exception](LICENSE.exception) lets you distribute them, including the
helper code rupam copies into them, under any terms you like.
