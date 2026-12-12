# Reread and speed: what is left

Open work after the stack #43 → #44 → #45 → #46.

## Spec gaps

- `matches(r"...")` (C249, pending). The spec's regex dialect matches by
  code point with ASCII shorthand classes; the `re` library matches bytes,
  so a selector built on it would differ on non-ASCII column names. It needs
  one regex implementation of `docs/spec/stdlib.md`'s rules, shared with the
  string functions.
- The same section says patterns are validated during checking; `str_detect`
  and the other string functions pass patterns to the target unchecked.

## Decisions for the author

1. Run macOS Intel (22 min) only on `main`.
2. Run r-dplyr's compiled conformance scripts two to four at a time; each
   still runs standalone in a fresh `Rscript`.

## Speed

- A long-lived r-tidypolars worker slows down as definitions and tables
  accumulate: a program that runs in 2 s in a fresh process took 273 s after
  a few hundred others. Differential now resets its sessions per program
  (#43), but a long REPL or editor session would hit the same growth. Find
  what accumulates in the R worker (polars objects held by globals, check
  attributes inherited through bound tables) and release it.
- DuckDB links stay slow on local Windows without an installed lld; DuckDB
  is expected to be removed, so no further work on its link.

## Reread

Remaining modules, line by line: `infer`, `fact`, `interval`, the rest of
`verbs`, `parser`; then lowering and hosts, `lib/native`, `bin`, `dev` and
the tests. Leave behaviour unchanged unless the spec says otherwise; record
spec gaps as pending conformance cases.
