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

- `test (macos-15-intel)` is a required check on `main` but no longer runs
  on pull requests (#43); remove it from the required checks.

## Speed

- DuckDB links stay slow on local Windows without an installed lld
  (`winget install LLVM.LLVM`); DuckDB is expected to be removed, so no
  further work on its link.

## Reread

Remaining modules, line by line: `infer`, `fact`, `interval`, the rest of
`verbs`, `parser`; then lowering and hosts, `lib/native`, `bin`, `dev` and
the tests. Leave behaviour unchanged unless the spec says otherwise; record
spec gaps as pending conformance cases.
