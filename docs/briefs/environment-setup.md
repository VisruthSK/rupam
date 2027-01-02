# Environment setup

`rupam env` gives a project the interpreter packages its target needs, in one
command. Nothing is built yet. The author asked for it in beta.0 on 1 January
2027; the proposal below still needs the author's decisions.

## Problem

Rupam is one binary, but sessions and `rupam run` need Python or R packages.
Without them, a new user's first command fails:

```text
rupam ❯ read_csv("penguins.csv")
  host-failure
  No module named 'polars'
```

The message does not say which Python ran or what to do next. Rupam already
[uses a project's environment](../spec/projects.md#environments) when there is
one. This brief covers creating it.

## Proposal

`rupam env` reads the target from `rupam.toml` or `--target` and hands the work
to the language's own tool:

| Target | Tool | Files | Packages |
| --- | --- | --- | --- |
| `python-polars` | uv | `pyproject.toml`, `uv.lock` | `polars`, `data-dict-yaml` |
| `r-tidypolars` | renv | `renv.lock`, `renv/`, `.Rprofile` | those of `r-dplyr`, `polars`, `tidypolars` |
| `r-dplyr` | renv | `renv.lock`, `renv/`, `.Rprofile` | `dplyr`, `tidyr`, `lubridate`, `jsonlite`, `arrow`, `tzdb` |

- Each backend declares its packages and version floors once. `rupam env`, the
  diagnostics and the documentation read that declaration.
- R packages that are not on CRAN come from R-multiverse.
- An existing environment keeps its packages and versions. Rupam adds only what
  is missing, and a second run changes nothing.
- It prints what it will install first. Opening a project never installs.
- A failed or cancelled run leaves the project's files as they were.
- A missing package becomes its own diagnostic. It names the interpreter and the
  package, and suggests `rupam env`.

## Decisions for the author

1. **Missing uv or renv.** Recommended: stop and say how to install it. The
   alternative is for Rupam to install it.
2. **No `rupam.toml`.** Recommended: require `--target` and create the file. The
   alternative is a shared environment for the user, which also covers a REPL
   opened outside any project.
3. **Contracts on an R target.** The `data-dict` CLI is a Python package.
   Recommended: run it through uv when a program uses contracts.
4. **The REPL.** Recommended: only suggest the command. The alternative is an
   `:env` command that installs and restarts the worker.

## Done when

- On Linux, macOS and Windows, a machine with only Rupam and uv, or Rupam, R and
  renv, runs the example programs after one `rupam env`.
- Tests cover a fresh project, an existing environment, a second run, no network
  and cancellation.
- The specification's [Projects](../spec/projects.md) page defines the command,
  and its entry in [Future](../spec/future.md#environment-setup) is removed.
