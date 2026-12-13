# Alpha.2: what is left

Open work after the stack #43 → #44 → #45 → #46. Performance work is in
[its own brief](performance-remaining.md).

## Reread

Remaining modules, line by line: `infer`, the rest of `verbs`, `parser`;
then lowering and hosts, `lib/native`, `bin`, `dev` and the tests. Leave
behaviour unchanged unless the spec says otherwise; record spec gaps as
pending conformance cases.

## Spec gaps

- `Regex` as a value (C252, pending). `lib/regex.ml` implements the spec's
  dialect: `matches(r"...")` selects with it, and regex literals and literal
  `str_detect` patterns are validated during checking. A regex literal is
  not yet a value of type `Regex`, so it cannot be bound or passed to the
  string functions, which still take patterns as strings and pass them to
  the target. The type needs a lowering to stringr's and Polars' dialects,
  rejecting what they would read differently.

## Closing alpha.2

Mark roadmap item 8 done with its pull requests, update the active case
count in the roadmap, delete this brief and its index entry, and move
anything left to the brief or milestone it belongs to.
