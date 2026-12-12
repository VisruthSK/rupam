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
3. Reset differential sessions between programs, matching the reference
   evaluator's isolation.

## Speed

- Differential takes about 20 minutes on CI. 22 generated "composed helper"
  programs take over 5 s each and the worst 273 s, all of it on
  r-tidypolars: python-polars runs the same programs in under a second and
  the reference evaluator in milliseconds. Read the R that Rupam generates
  for one of them, find what tidypolars evaluates slowly, and fix the
  lowering.
- DuckDB links stay slow on local Windows without an installed lld; DuckDB
  is expected to be removed, so no further work on its link.

## Reread

Remaining modules, line by line: `infer`, `fact`, `interval`, the rest of
`verbs`, `parser`; then lowering and hosts, `lib/native`, `bin`, `dev` and
the tests. Leave behaviour unchanged unless the spec says otherwise; record
spec gaps as pending conformance cases.
