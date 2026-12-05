# A fast developer loop

**Status:** In review as pull request 20. Remaining: CI setup time, and
`viewer-sort` once index views land.

## Objective

One command checks a change on every platform the project ships. A new
branch builds in seconds from a shared cache. A performance claim comes from
a statistically sound comparison of two revisions. CI time is spent on
Rupam, not on installing toolchains.

Read first: `docs/spec/development.md`, `scripts/dev`, `.github/workflows/`,
`AGENTS.md`.

## 1. Every platform from `scripts/dev`

- Native Windows today needs an environment script that lives outside the
  repository: `PATH` set to the `rupam-win` opam switch and its Cygwin,
  `OPAM_SWITCH_PREFIX`, and `dune --root .`. Move that setup into
  `scripts/dev`, detected from the OS, so the same commands work everywhere:
  - `scripts/dev check` runs natively on Linux and macOS;
  - on Windows, `scripts/dev check` runs the native build, and
    `scripts/dev wsl check` runs the Linux suites in WSL as the unprivileged
    tester user.
- `scripts/dev all` runs the Linux and native Windows suites one after the
  other and prints one summary. Suites already write full logs under the
  build directory and print the tail of a failure.
- Targeted runs: `scripts/dev test PATH-OR-ALIAS` (for example
  `test/windows`, or `conformance --target r-dplyr`), so iteration never
  needs the whole suite.
- Before heavy suites, check free memory and run them sequentially when it
  is short, rather than failing partway.
- `scripts/dev worktree NAME` exists and copies the ignored vendor files.
- Document all of it in `docs/spec/development.md`; describe no environment
  variables there.

## 2. A shared build cache

- Enable dune's shared cache (`(cache enabled)` in the user's dune config, or
  `DUNE_CACHE=enabled` from `scripts/dev`) for the WSL and Windows switches.
  Then a new worktree or a branch switch reuses every unchanged artefact,
  including the vendored C libraries. CI already sets `DUNE_CACHE`.
- One build directory per worktree, named after it, so worktrees never wait
  on each other's dune lock.

## 3. Benchmarks with foil

Use [foil](https://github.com/VisruthSK/foil) for every performance claim.
It runs the baseline and candidate revisions in randomised pairs, each in its
own clean worktree, and reports the effect with a Bayesian bootstrap
interval. That replaces the alternating ad hoc scripts used so far.

- Add `foil.toml` with:
  - `worktree-startup = ["scripts/dev", "build", "--release"]`
  - benchmarks, each a `rupam` command:
    - `check-csv-warm`, `check-parquet-warm`;
    - `check-csv-cold`, whose `startup-each-run` evicts the file: `drop_caches`
      through a small helper on Linux, `purge` on macOS, and on Windows a file
      read with direct I/O;
    - `bind-first-rows`: `rupam repl` piped one binding, reporting time to the
      first page;
    - `viewer-sort`, once index views land.
- `scripts/dev data SIZE` generates the benchmark inputs deterministically, so
  every machine measures the same bytes: CSV with quotes, missing values,
  dates and long strings, and Parquet with string and Float columns.
- A pull request that claims a speed-up includes the `foil` report for the
  machines it ran on (CPU, cores, drive, OS). Measure cold first, and never
  tune for one machine (`AGENTS.md`, Performance).
- In CI, a `foil` job on Linux benchmarks every pull request against its base
  and posts the report as a comment, as loo does with touchstone; it catches large
  regressions. Its interval is reported, not enforced.

## 4. CI on standard steps

- **R:** use `r-lib/actions/setup-r` with `use-public-rspm: true`, so Linux
  installs binary packages. Use `r-lib/actions/setup-r-dependencies` with its
  built-in cache, declaring packages in a `DESCRIPTION`-style file under
  `.github/`, so the cache key follows them.
- **Python:** `astral-sh/setup-uv` with `enable-cache: true` and the lock file
  as the cache key.
- **OCaml:**
  - `ocaml/setup-ocaml` with its cache, then the locked `_opam` restore as now;
  - the Cygwin compiler from the pinned mirror (merged in pull request 16);
  - on Linux, pin the apt mirror only if setup time shows it is the delay.
- **Fast paths:**
  - `paths-ignore` or a changes filter skips the compiler jobs for
    documentation-only and Lean-only changes; the formalization branch
    started this;
  - `concurrency` cancels superseded runs on the same branch.
- Report each job's setup time against its test time. Setup over half the
  job is a defect to fix.

## 5. Edits that survive escaping

`dev/edit.py` takes raw old and new blocks from standard input and applies
them exactly, with no shell or language escaping in between. Make it the
documented way to edit in `AGENTS.md`, add `--check` to print the resulting
diff without writing, and keep the pre-commit control-character check as the
backstop.

## Done

- `scripts/dev all` on Windows runs both platforms from a fresh clone
  following only `docs/spec/development.md`.
- A second worktree's first build reuses the cache: report its time.
- `foil` reports exist for at least one change, cold and warm.
- CI setup time is under a third of each job's total; report before and after.
