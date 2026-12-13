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

## Conformance cases written once

Cases live in `docs/spec/conformance.md` and again in `test/conformance/*.toml`,
and the TOML files carry no title. Make the TOML files authoritative: each gets
a title and a spec section, and the spec's table is generated from them. CI
fails when they differ.

## Speed

- DuckDB links stay slow on local Windows without an installed lld
  (`winget install LLVM.LLVM`); DuckDB is expected to be removed, so no
  further work on its link.

## Reread

Remaining modules, line by line: `infer`, the rest of `verbs`, `parser`;
then lowering and hosts, `lib/native`, `bin`, `dev` and the tests. Leave behaviour unchanged unless the spec says otherwise; record
spec gaps as pending conformance cases.
