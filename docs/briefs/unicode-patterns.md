# Unicode in patterns

`\d`, `\w`, `\s`, `\b` and `\B` mean ASCII today, so `r"^\w+$"` does not match `café`.
They should cover Unicode letters, digits and spaces, and a pattern should still
have one meaning on every target.

## The problem

Each target has its own version of Unicode and its own definition of a word:

| Target | Engine | `\w` |
| --- | --- | --- |
| `r-dplyr` | ICU, in the installed `stringi` | ICU's word characters |
| `r-tidypolars`, `python-polars` | the Rust `regex` crate, in the installed `polars` | the Unicode definition in UTS 18 |
| the reference evaluator | OCaml, with `uucp` | the definition that Rupam chooses |

A letter that a later version of Unicode added is a word character in one target
and not in another. The difference depends on what is installed, so testing one
version does not settle it.

## What to build

- Rupam chooses one version of Unicode, the one in `uucp`, and one definition of each
  class: `\w` is Alphabetic, M, Nd, Pc and Join_Control, `\d` is Nd, and `\s` is
  White_Space. This is the definition in UTS 18.
- The compiler never writes `\w` in a script. It writes something that has the same
  meaning in every version of the engine.
- `\b` and `\B` follow from `\w`.
- The reference evaluator uses the same tables.

## Choices to settle first

1. **How a script writes a class.** Explicit ranges are exact everywhere, but `\w` has
   hundreds of them, so scripts would be hard to read. The name `\w` is readable,
   but a script then follows the installed engine. A middle way is to write
   the name and check when the session starts that the engine agrees with the
   tables. A target program runs no checks, so there the difference would remain.
2. **`\b` in Polars.** The Rust engine has no lookaround, so a boundary for a class
   written as ranges has no direct spelling.
3. **How to ask for ASCII digits.** `[0-9]` already does.

## Done means

- One conformance case for each class has letters from several scripts, a combining
  mark and a character that the oldest supported engine does not know, and passes on
  every target.
- A test compares each engine with the tables for every code point.
- `stdlib.md` no longer says that the classes are ASCII.
