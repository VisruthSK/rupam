# Unicode in source, and strings the compiler reads as text

Rupam source should accept Unicode the way Julia does, for names and for
operators, and no program should be able to look different from what it does.
The author asked for this on 2026-12-30, after reading
<https://boppreh.com/parsing> and <https://boppreh.com/strings>.

Land it as two pull requests, in this order. The first has sections 1 and 3, and
the second has sections 2 and 4 with Tab completion. Each has its own specification
text and conformance cases.

## What happens today

Each of these was run on a build of 2026-12-30.

| Source | Today |
| --- | --- |
| `s := "{a <=}"` on line 2 | `incomplete-input` reported at line 3, column 1 |
| `"{str_length("x")}"` | `bad-interpolation`: `Unclosed {` |
| a string with the byte `FF` | `check` accepts it |
| `s := "call rp_int_sum"` compiled to `r-tidypolars` | the script defines `rp_int_sum` and what it uses, and never calls them |
| a string or comment with U+202E | accepted, and printed raw |
| `café` with U+00E9, then `café` with U+0301 | two different names |
| a file that starts with a byte order mark | `Invalid Unicode identifier` at 1:1 |
| curly quotes, a no-break space, `≤` | `Invalid Unicode identifier` |
| `x₁ := 1` | `Invalid Unicode identifier` |
| `α := 1` compiled to R or Python | the script calls it `v__`; `xᵢ` becomes `x___` |

## 1. Bugs

- **Interpolation:** the lexer copies the text of a `{...}` hole and parses it
  again. Lex the hole in place, as tokens of the same stream, so that every
  position is right by construction, nested strings work, and `{x=}` is
  recognised from its tokens. `Frontend.slot` then no longer looks for a trailing
  `=` in text. An unfinished hole inside a closed string is an error at that
  hole, never `incomplete-input`.
- **UTF-8:** a source file or REPL entry that is not valid UTF-8 is a
  `syntax-error` at the first bad byte. A byte order mark at the start of a file is
  ignored.
- **Helpers in scripts:** `Preamble.used` searches the printed program for words.
  Collect the helpers that a program calls from the host syntax tree instead, and
  the dependencies between helpers once, from their definitions. Text in a string,
  a column name or a path never adds a helper.
- **Grammar:** the grammar has no conflicts now. Run Menhir with `--strict`, so a
  new ambiguity fails the build.

## 2. Names

- **Letters:** a name keeps the XID rule. It may also contain subscript digits, as
  in `x₁`. Superscripts are not allowed in names, because `x²` reads as a power. The
  error suggests `x^2`.
- **One spelling:** names are compared in NFC, so both forms of `café` are one
  name. `µ` (U+00B5) is `μ` (U+03BC) and `ɛ` is `ε`, as in Julia. `fmt` writes the
  normal form.
- **Not in names:** characters whose NFKC form differs, except the subscripts and
  the two letters above (this excludes `ﬁ`, full-width letters and mathematical
  bold), and characters that do not show. The error names the character and gives
  the plain name when there is one.
- **Lookalikes:** two names in one program that differ but look the same, such as
  Latin `a` and Cyrillic `а`, are an error that shows both, with their code points.
  Use the skeletons of UTS 39, and compare only when at least one of the two names
  has a character outside ASCII, so `l1` and `ll` are fine. Mixing Greek with Latin
  stays allowed: `Δx` and `μ_hat` are ordinary names. `α`, `γ`, `ι`, `ν`, `ρ`, `σ`,
  `υ`, `Θ` and `θ` are not lookalikes of Latin letters. Omicron, the Greek capitals
  that match Latin ones, and Cyrillic letters still are.
- **Case:** letters without case, such as `値`, start a value, as they do now. A
  script without case gets no new syntax for types: a type can start with any capital
  letter, as in `T値`. The specification says so.
- **Columns:** data is never changed. A written column name matches a column in this
  order: exactly, then by NFC, then without the characters that do not show. Two
  columns that match at the same step are an error that lists them. The script uses
  the name that the file has, with hidden characters escaped.
- **Scripts:** keep a name as it is written where the target allows it, so `α` stays
  `α`. Python folds names by NFKC, so `xᵢ` and `xi` would be one variable there: test
  for a clash after folding, and rename on a clash. R needs backticks for some names.
  Prefer a readable rename to `v__`, such as `x_1` for `x₁`.

## 3. Hidden and lookalike characters outside names

- **Hidden characters:** in strings, regexes, paths, comments and backticks, reject
  direction controls (U+061C, U+200E, U+200F, U+202A to U+202E, U+2066 to U+2069),
  control characters other than tab, U+00AD, U+200B, U+2060, U+FEFF, U+2028, U+2029
  and tag characters. The error gives the `\u{...}` to write in a string. Comments
  have no escape, so the fix there deletes the character.
- **Joiners:** U+200C and U+200D stay allowed in strings and comments. Persian,
  several Indic scripts and emoji need them.
- **Shown values:** wherever the REPL, the console or an error shows text, print the
  same characters as `\u{...}`, joiners excepted. Written files and `cat`-like output
  of a program keep the text exactly.
- **Pasted text:** curly quotes, a no-break space, `−`, `–` and full-width punctuation
  outside a string give an error that names the character, with a fix that writes the
  plain one. Do not accept them silently.
- **Strings stay as written:** no normalisation of text values. `stdlib.md` already
  says so.

## 4. Operators

Accept `∈`, `∉`, `≤`, `≥`, `≠` and `→` for `in`, `not in`, `<=`, `>=`, `!=` and `->`,
and `×`, `¬`, `∧` and `∨` for `*`, `not`, `and` and `or`. `≈` already works. `÷`, `√`
and `∘` are not operators. Each is the same token as its ASCII spelling, so
nothing after the lexer changes. `fmt` keeps the spelling that was written, as
`future.md` says. Tab turns `\in`, `\notin`, `\le`, `\ge`, `\ne`, `\to`,
`\approx`, the Greek letters and `\_1` into the character, in the REPL, the console
and the language server. Move the section from `future.md` to `syntax.md`, and say
there that Rupam source supports Unicode names and operators as Julia does, with the
limits above.

## Implementation

- `uucp` 18.0.0 is installed and has the XID and general category data. NFC needs `uunf`,
  from the same author: ask the orchestrator before adding any other dependency.
- Generate the lookalike table from Unicode's `confusables.txt` of the same version
  as `uucp`, limited to characters that names allow. Check in the script, its input
  version and the result.
- Keep one module that classifies characters. The lexer, `Identifier`, `Display`,
  completion and the language server all ask it.
- ASCII source must not lex measurably slower. Measure with `rupam_dev measure`.

## Verification

- A conformance case for every row of the first table and every rule.
- Properties: `fmt` keeps the meaning of a program with random allowed names; two
  names are the same exactly when their normal forms are; no accepted source has a
  hidden character outside an escape; every position in a hole falls inside that hole.
- Compile programs with Greek, accented, Chinese and subscripted names to every
  target and run them, including a pair that Python folds together.

## Decided by the author

- `×` is another spelling of `*`, and `¬`, `∧` and `∨` are other spellings of `not`,
  `and` and `or`. `÷`, `√` and `∘` are not added.
- A script without case gets no new syntax for types.
- The Greek letters listed under Lookalikes are not lookalikes of Latin letters.

Bring any rule above that does not work as written to the author.
