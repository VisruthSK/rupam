# Alpha.2: what is left

Open work after the stack #43 → #44 → #45 → #46. Performance work is in
[its own brief](performance-remaining.md).

## Reread

Remaining modules, line by line: lowering and the hosts (`dplyr`, `r_host`,
`python_host` and the rest of `polars`), `lib/native`, `bin`, `dev` and the
tests. `infer`, `verbs` and `parser` were reread in pull request 50. Leave
behaviour unchanged unless the spec says otherwise; record spec gaps as
pending conformance cases.

## Spec gaps

- `Regex` as a value (C252, pending). `lib/regex.ml` implements the spec's
  dialect: `matches(r"...")` selects with it, the reference evaluator
  matches with it, and `str_detect` patterns are validated during checking
  and lowered to ICU (stringr), Rust (Polars) and Python `re` with the same
  meaning. A regex literal is not yet a value of type `Regex`, so
  `str_detect` takes its pattern as a string literal.
- `t"..."` time literals (C257) are in the spec's literal table but not in
  the lexer.

## Paths and string escapes

Specified in pull request 51; C260 to C269 and C264 to C266 are pending.
Strings take only `\\ \" \' \n \t \r \{ \} \u{hex}`, with `\{` and `\}`
replacing `{{` and `}}` (the lexer, `Syntax` and `Format` printers, and the
`bad-interpolation` message). `p"..."` is a `Path` resolved against the
directory holding `rupam.toml`, or the program's or script's own directory;
its pieces are evaluated during checking. Readers and writers take a `Path`,
and a string literal there is read as one. Generated R builds paths with
`fs::path`, generated Python with `pathlib.Path`, from the root and the
components. `absolute(p)` lowers to `fs::path_abs` and `Path.absolute()`.

## Closing alpha.2

Mark roadmap item 8 done with its pull requests, update the active case
count in the roadmap, delete this brief and its index entry, and move
anything left to the brief or milestone it belongs to.
