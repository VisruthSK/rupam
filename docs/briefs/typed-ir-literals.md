# Typed IR for checked literals

Branch `typed-ir`, on top of `reread-hosts` (#53). Work in progress: the tree
does not build yet. Approved by the author on 2026-12-13.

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

## Remaining, in build-error order

1. `dplyr.ml` and `python_host.ml` constant tables: `Regex r -> String
   (Regex.source r)`, `Picture p -> String (Date_format.strftime p)`.
2. `parse_date`: in dplyr, r_host, polars and python_host, match
   `Builtin (Parse_date, [ s; { node = Constant (Picture p) } ])` and lower with
   `Date_format.strftime p`; dplyr validates with `Date_format.pattern p`. Delete
   `Dplyr.date_pattern`, the `Parse_date` row in `Dplyr.dates`, the polars
   `Host.patterns` re-match and the `invalid_arg "checked literal"` arms.
   Keep `Dplyr.regex_literal`: tidypolars `Starts`/`Ends` still use it.
3. `Host.patterns`: keep only `Detect, [ x; Constant (Regex r) ] -> Text
   (Regex.lower dialect r)`. Delete `Host.date_picture`.
4. `Shown`: in dplyr, polars, python_host and r_host, `Some (Number_format s)`
   goes the number path and `Some (Date_picture p)` uses `Date_format.strftime
   p`.
5. `Absolute_path location`: replace the `Builtin (Absolute, [ Constant (Path
   _) ])` arms in dplyr, r_host and python_host. In polars, delete the dead
   `Builtin (Absolute, _)` arm and lower it as a scalar literal. In the
   reference evaluator, `Reference.run ~root` rewrites `Absolute_path p` to
   `Location.absolute ~root p`.
6. Reference: `Regex r` displays `r"<source>"`; `Detect` uses `Regex.search r`;
   `Parse_date` uses `Date_format.read p`; a `Shown` date uses
   `Date_format.render p`.
7. Then `scripts/dev fmt`, `scripts/dev unit`, `scripts/dev promote` (strip
   CRLF), and check the `transform-ir` expect output with the new sexps. No
   behaviour or generated-code change is intended apart from sexp dumps.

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
