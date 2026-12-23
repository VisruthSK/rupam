# Typed IR for checked literals

Branch `typed-ir` (#54), on top of `reread-hosts` (#53). Approved by the author on
2026-12-13. Implemented, including the follow-up decisions below.

## Goal

The checker parses regex patterns, date pictures and `absolute()` paths once
and keeps the parsed value in the typed IR. Backends and the reference
evaluator only lower it; nothing parses a literal twice and no backend matches
the shape of a checked argument.

## Done on the branch

- `Regex.t` is `{ source; tree }`, with `Regex.source` and `sexp_of_t`.
- `Date_format` gains `picture` (YYYY-MM-DD text), `pattern` (an anchored
  validation regex built from the pieces) and `sexp_of_t`.
- `TransformIR.constant`: `Regex of Regex.t` and `Picture of Date_format.t`.
- `TransformIR.format = Number_format of string | Date_picture of
  Date_format.t`; `Shown of expr * format option`.
- New node `Absolute_path of string`, produced by `Builtins.apply` for
  `absolute(p"...")`; added to `exists`, `map` and `Helper`.
- Checker: `Terms.constant` parses `r"..."`; `Builtins` turns a `str_detect`
  pattern into `Constant (Regex r)` typed `Regex` and a `parse_date` format into
  `Constant (Picture p)`; `Infer.interpolate` builds the typed format;
  `verbs.ml` `matches()` uses a parsed `Regex` directly.
- `Builtins` call checks now read the shared `constant_argument` table. The
  earlier commit `ef14b0e` claimed this, but the edit had not applied.

## Also done

- Backends lower `parse_date` from the picture (dplyr validates with
  `Date_format.pattern`), `Shown` dates with `Date_format.strftime`, and
  `Absolute_path` through each host's file path. `Host.date_picture`,
  `Dplyr.date_pattern` and the checked-literal `invalid_arg` arms are gone;
  `Host.patterns` only lowers a parsed `str_detect` pattern.
- The reference evaluator holds parsed `Regex` and `Picture` values and
  resolves `Absolute_path` against the root `Reference.run` is given.

## Follow-up decisions

- The lexer recognizes `{x::spec}`; the checker interprets the spec using
  the type of `x`.
- Generated code uses `rp_root`, covered by the existing `rp_` reservation.
- Sort metadata carries resolved schema positions and directions. Projection
  remaps the positions; the session resolves their display names from the
  final schema.
- `Display` provides the date, time and regex literal renderers.

## Review follow-up on #54

The review reproduced the following failures on `0d39be4`, after all
twelve checks on that commit had passed.

- Running `rupam-dev eval` on a table could overwrite and delete a caller's
  `rupam-script-result-0.parquet`. The compiled runner now reserves its own
  temporary file, removes it on every exit and uses the checker's public
  projection to write the result. It elaborates the program once. All
  evaluators resolve inputs against the same project or marker directory.
- A shared `render(x) := "{x}"` quoted text and regex patterns and printed
  dates as day counts in R. Helpers with type-dependent interpolation or
  constructor fields now specialize at the call site. Python variants keep
  tuple indexing and equality and carry the field descriptors needed to
  display nested dates, times, patterns and ordinary tuples.
- Removing a restricted column before a sort key shifted the key's
  position. The public projection now remaps the visible order prefix.
- Subtracting one day from `d"0001-01-01"` reached a Python overflow. Python
  now reports `dialect-capability` for a scalar outside years 0001–9999. The
  author then limited dates to 0001-01-01 through 9999-12-31 in every dialect
  (`date-year-range`). `Calendar` holds the range; sessions check parsed and
  computed dates, and target programs stay unchecked. The limit exists only
  because of Python's `datetime.date` and should be investigated and lifted
  (`docs/spec/future.md`, "Wider date range").
- A month shift past the Polars range, such as
  `d"2026-03-14" + months(9999999)`, was a Python `host-failure`. The scalar
  shift now computes the month itself and reports `dialect-capability`.
- Both R targets lowered `==` on every type to R's elementwise `==`:
  `[1, 2] == [1, 2]` was `FALSE`, and tuples, records and variants failed in
  the host. The base branch has the same bug. `rp_equal` now compares these
  values by structure, and `in` uses it for composite elements. Scalars keep
  the native `==`. The reference compares record fields by name, as Python
  already did (`structural-equality`).

## Reproduction and verification

Run `scripts/dev check` from the stack tip. The focused cases are in
`test/integration/checked-literals.t`, `restricted.t`, `variant.t` and
`test/unit/core_test.ml`, and conformance case `structural-equality`. The table
test uses a disposable marker in the cram sandbox. Keep reproductions of the
old deletion bug in a scratch directory.

For a manual differential check, run
`scripts/dev eval 'render(x) := "{x}"` with a second line calling
`(render("hi"), render(r"^a"), render(d"2026-03-14"))` in the same source
argument. The expected result is `("hi", "^a", "2026-03-14")` on all targets.

## Remaining scope

The portable numeric formatting grammar and allocation limits belong to
alpha.3. PR #55 is closed. Recheck CI on the
actual merge tip whenever the stack moves.
