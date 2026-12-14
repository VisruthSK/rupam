# Typed IR for checked literals

Branch `typed-ir` (#54), on top of `reread-hosts` (#53). Approved by the author on
2026-12-13. Implemented; the remaining work is the stringly typed list below.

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

## Further stringly typed spots to type

Found in the stack review; each needs the author's call before changing:

- `Builtins.standardizer_names` and `Infer.safe_helpers` are string-keyed
  lists looked up twice; derive them from variants with
  `[@@deriving enumerate]`.
- Frontend splits `{x:spec}` by charset and `looks_like`. The lexer's `hole`
  could split the format at one syntactic rule, with the checker classifying it.
- Generated names `ROOT` and the `rp_` prefix are both reserved by string; one
  `rp_root` would fall under the existing prefix rule (changes generated text).
- `Session.ordering` compares sort keys by column name strings.
- Literal rendering of `d"…"`, `t"…"` and `r"…"` is repeated in `Syntax`,
  `Infer` and the reference; one `Display` function per prefix.
