# Syntax

## Lexical rules

- Source files are UTF-8 with the extension `.rp`. A byte that is not valid
  UTF-8 is a syntax error at that byte, in a file and in the REPL. A byte
  order mark at the start is ignored.
- Source holds no character that hides what a program does. Direction controls
  (U+061C, U+200E, U+200F, U+202A to U+202E, U+2066 to U+2069), control
  characters other than tab and line ends, U+00AD, U+200B, U+2028, U+2029,
  U+2060, U+FEFF and tag characters are a syntax error everywhere, comments
  included. A string writes one as `\u{hex}`. U+200C and U+200D, which Persian,
  several Indic scripts and emoji need, are allowed in strings and comments.
- Curly quotes, `−`, `–`, spaces other than the ordinary one and full-width
  punctuation are a syntax error outside strings and comments; the error names
  the character and the plain one to write.
- `#` starts a comment that runs to the end of the line.
- Spaces and indentation separate tokens and are otherwise insignificant.
- Identifiers are Unicode XID with `_`; see
  [Unicode names and operators](#unicode-names-and-operators). Types, constructors and type
  constants start uppercase; values and functions start lowercase. Backticks
  quote any other name: `` `gross revenue` ``. A backtick inside is doubled.
- Keywords: `in fn if else match match? type new deriving set contract
  import as and or not TRUE FALSE None end todo`.
- `todo` is a typed hole ([Agents](agent-interface.md#holes)).
- `name := value` binds; `f(x) := body` defines a function and `fn(x) body`
  is an anonymous function. `let` is not a keyword, and a program that uses
  it is a syntax error.
- A newline ends an item once the item is complete. A line
  continues inside open brackets, after a trailing operator, `:=`, `=`, `=>`
  or `,`, and when the next line starts with `|>`, `|`, `else` or a closing
  bracket. `a` followed by a line `+ b` is two items; write `a +` then `b`.
- `;` also ends an item, so `a := 1; b := 2` is two items. A `;` ends the
  item even where a newline would continue it, and is a syntax error inside
  parentheses or square brackets. `rupam fmt` removes every `;`.
- Every comma-separated list may end with a comma: arguments, parameters,
  lists, tuples, records, match arms, patterns, type arguments and fields.
  `rupam fmt` drops the trailing comma on a single line and writes one after
  each line of a broken list.
- `:=` declares a name: a binding, a function, or a column of a table verb.
  `=` passes configuration. The operator alone decides: in `mutate`,
  `summarize`, `select`, `rename` and `distinct` a `:=` argument declares a
  column whatever its name, so `mutate(by := region, by = region)` declares a
  column `by` and groups by `region`. `names_to` and `values_to` in
  `pivot_longer` take `:=`. A `=` argument must name one of the verb's
  configuration parameters, such as `by = g`, `missing = skip` or
  `cols = (a, b)`. Record fields use `=`. Writing `=` where a column is
  declared, or `:=` where configuration is passed, is a `wrong-arguments`
  error that names the right operator. `rupam fmt` keeps the operator as
  written.

## Unicode names and operators

Source supports Unicode names and operators as Julia does, within these limits.

- A name may also hold the subscript digits, as in `x₁`, but not start with one.
  Superscripts are not allowed: for a power, write `x^2`.
- Names are compared in Unicode normal form NFC, so the two ways to write `é` are
  one name. `µ` (U+00B5) is `μ` (U+03BC), and `ɛ` (U+025B) is `ε` (U+03B5).
  `rupam fmt` writes the normal form.
- A character whose compatibility form (NFKC) differs is not allowed in a name:
  ligatures, full-width letters and mathematical alphabets. Subscripts are the
  exception. A character that does not show is not allowed either. The error
  names the character, and the plain name when there is one.
- Two names in one program that look the same but differ, such as Latin `a` and
  Cyrillic `а`, are an `ambiguous-name` error that shows both characters. Names
  look the same when their skeletons in Unicode Technical Standard 39 are equal.
  Two ASCII names are never compared, and neither are two names in backticks.
  `α`, `γ`, `ι`, `ν`, `ρ`, `σ`, `υ`, `Θ` and `θ` do not look like Latin letters.
- A type starts with any capital letter of any script. A script without case has
  no other way to mark a type, so a name such as `値` is a value and `T値` is a type.
- Backticks keep a name exactly as it is written.
- A written column name matches a column of the table exactly, then in NFC, then
  without the characters that do not show. Two columns that match at the same step
  are an `ambiguous-name` error. The name in the data never changes, and the target
  program uses that name.
- A target program keeps a variable name where the target allows it, and otherwise
  uses a readable one, such as `x_1` for `x₁`. Python compares names in NFKC, so two
  names that are one name there get different ones.

| Operator | Also written | Tab completes |
| --- | --- | --- |
| `in` | `∈` | `\in` |
| `not in` | `∉` | `\notin` |
| `<=` | `≤` | `\le` |
| `>=` | `≥` | `\ge` |
| `!=` | `≠` | `\ne` |
| `~=` | `≈` | `\approx` |
| `->` | `→` | `\to` |
| `*` | `×` | `\times` |
| `not` | `¬` | `\neg` |
| `and` | `∧` | `\wedge` |
| `or` | `∨` | `\vee` |

Both spellings are the same operator, and `rupam fmt` keeps the one written. In the
REPL, the console and an editor, Tab after a backslash name writes the character:
the operators above, the Greek letters, such as `\alpha` and `\Delta`, and the
subscript digits, such as `\_1`.

## Literals

| Form | Type |
| --- | --- |
| `42`, `1_000_000` | `Int` |
| `3.5`, `1e-3`, `2.0` | `Float` |
| `TRUE`, `FALSE` | `Bool` |
| `None` | `T?` |
| `"text {expr}"` | `String` |
| `p"data/{year}/sales.csv"` | `Path` |
| `d"2026-11-24"` | `Date` |
| `t"09:30"` | `Time` |
| `t"2026-11-24 09:30 America/Los_Angeles"` | `DateTime<"America/Los_Angeles">` |
| `r"^[A-Z]{3}\d+$"` | `Regex` |
| `[1, 2, 3]` | `[Int]` |
| `{site = "MRS", n = 3}`, `{site, n}` | `{site: String, n: Int}` |

- `1` is `Int`; `1.0` is `Float`. A literal adapts to an expected numeric
  type only when exactly representable. Defaulting happens after inference;
  unsolved numeric literal constraints generalise with functions. Underscores
  may occur singly between any two digits, including fraction and exponent
  digits; no fixed grouping width is required. They are ignored numerically.
- Date, time and regex literals are validated statically. A time is
  `t"hh:mm"` or `t"hh:mm:ss"` in ISO 8601 extended form, 24-hour, from
  `00:00` to `23:59:59`, in whole seconds.
- Strings interpolate `{expr}`, `{expr::spec}` and `{expr=}`. A slot holds the
  tokens of one expression on one line, including other strings and their
  slots. `::` outside any brackets in the slot starts the format spec, and a
  final `=` asks for the echo. A single `:` belongs to the expression. An
  unfinished or unclosed slot is an error inside that slot, never an
  unfinished program. A slot holds no comment. `{expr}` inserts
  `String(expr)`, the rupam display format ([Conversions](types.md#conversions)),
  and requires a `showable` type. `{expr=}` inserts the expression's source
  text, `=`, then its display. Specs follow Python's format mini-language for
  numbers (fill, alignment, sign, width, `,` grouping, precision and the
  types `d`, `f`, `e`, `g` and `%`) and, for dates, the ISO 8601 pictures of
  `parse_date` ([Standard library](stdlib.md#dates-and-times)); a spec of the wrong
  type is a type error. Interpolation lifts: a string with an optional part
  is optional and missing where that part is missing. `\{` and `\}` are
  literal braces.
- `\` is the only escape character. A string accepts `\\`, `\"`, `\'`, `\n`,
  `\t`, `\r`, `\{`, `\}` and `\u{hex}`, a Unicode scalar value of one to six
  hex digits; any other escape is a syntax error.
- Text is never normalized or changed. Where the REPL, the console, an error or
  a printed value shows text, the hidden characters above appear as `\u{hex}`.
  Written files keep the text exactly, and a compiled script writes such a
  character as an escape.
- `"""` strings span lines and strip common indentation.
- `p"..."` is a path ([Reading and writing](tables.md#reading-and-writing)).
  It interpolates like a string, separates directories with `/`, and is
  resolved against the project root. Its only escapes are `\"`, `\{` and `\}`;
  any other `\`, as in a pasted `C:\new\data`, is an error whose mechanical
  fix replaces it with `/`. Every interpolated piece is a
  [constant](types.md#constants) and takes no format spec.

## Grammar

```ebnf
program       = { item , end } [ item ] ;
item          = declaration | expr ;
end           = newline | ";" ;

declaration   = "import" "contract" string "as" ident
              | "set" setting "=" ident
              | "import" ( "r" | "python" ) string "{" foreign_sig { end foreign_sig } [ end ] "}"
              | "import" ident [ "as" ident ]
              | "type" Ident [ type_params ] "=" type_body
              | binding ;
foreign_sig   = ident "(" [ field_type { "," field_type } ] ")" ":" type ;
setting       = "missing" | "group_missing" ;
type_body     = type
              | "new" type [ "deriving" "(" ident { "," ident } ")" ]
              | "|" variant { "|" variant } [ "deriving" "(" ident { "," ident } ")" ] ;
variant       = Ident [ "(" field_type { "," field_type } [ "," ] ")" | "=" stored_value ] ;
stored_value  = string | signed_number | "TRUE" | "FALSE" ;
field_type    = ident ":" type ;
type_params   = "<" ident { "," ident } [ "," ] ">" ;
params        = [ param { "," param } [ "," ] ] ;

binding       = ident [ type_params ] "(" params ")"
                [ ":" type ] ":=" expr
              | pattern [ ":" type ] ":=" expr ;

param         = pattern [ ":" type ] [ "=" expr ]
              | "..." ident [ ":" type ] ;

expr          = "fn" "(" params ")" expr
              | "if" "(" expr ")" expr "else" expr
              | "match" expr { "," expr } "{" arm { "," arm } [ "," ] "}"
              | "match?" expr "{" arm { "," arm } [ "," ] "}"
              | block
              | pipeline ;
arm           = pattern { "," pattern } [ "if" expr ] "=>" expr ;
block         = "{" local end { local end } expr "}" ;
local         = binding | pattern ":=" expr "else" expr
              | "set" setting "=" ident
              | "assert" "(" expr "," expr ")" ;

pipeline      = formula { "|>" formula } ;
formula       = [ disjunct ] "~" disjunct | disjunct ;
disjunct      = conjunct { ( "or" | "∨" ) conjunct } ;
conjunct      = boolean_not { ( "and" | "∧" ) boolean_not } ;
boolean_not   = ( "not" | "¬" ) boolean_not | comparison ;
comparison    = fallback { compare_op fallback } ;
compare_op    = "==" | "!=" | "≠" | "~=" | "≈" | "<" | "<=" | "≤" | ">" | ">=" | "≥"
              | "in" | "∈" | ( "not" | "¬" ) ( "in" | "∈" ) | "∉" ;
fallback      = range [ "??" fallback ] ;
range         = sum [ ( between | ":" ) sum ] ;
between       = [ "=" | "<" ] ".." [ "=" | "<" ] ;
upto          = ".." [ "=" | "<" ] ;
from          = [ "=" | "<" ] ".." ;
sum           = product { ( "+" | "-" ) product } ;
product       = negation { ( "*" | "×" | "/" | "%" ) negation } ;
negation      = [ "-" ] power ;
power         = postfix [ "^" negation ] ;
postfix       = primary { "(" [ args ] ")" | "." ident | "[" index "]" } ;
args          = arg { "," arg } [ "," ] ;
arg           = type_arg_name "=" type
              | arg_name ( "=" | ":=" ) expr | arg_name "=" record_type | expr | "_"
              | "..." ident ;
type_arg_name = "schema" ;
record_type   = "{" field_type { "," field_type } [ "," ] "}" ;
arg_name      = bare_ident | quoted_ident ;
(* Preserve quoting in named arguments until contextual argument
   classification; see Tables. *)
index         = expr | "end" | upto expr | expr from ;

primary       = ident | Ident | "$" ident | "^" ident | literal
              | "(" expr ")"
              | "(" expr "," expr { "," expr } [ "," ] ")"
              | "[" [ expr { "," expr } [ "," ] ] "]"
              | "{" [ field { "," field } [ "," ] ] "}" ;
field         = ident [ "=" expr ] ;

pattern       = alternative { "|" alternative } ;
alternative   = "_" | ident [ "@" alternative ] | literal | signed_number
              | signed_number between signed_number
              | upto signed_number | signed_number from
              | Ident [ "(" pattern { "," pattern } [ "," ] ")" ]
              | "(" pattern "," pattern { "," pattern } [ "," ] ")"
              | "[" [ pattern { "," pattern } [ "," "..." [ ident ] ]
                      | "..." [ ident ] ] "]"
              | "{" field_pattern { "," field_pattern } [ "," [ "..." ] ] "}" ;
field_pattern = ident [ "=" pattern ] ;
signed_number = [ "-" ] numeric_literal ;

type          = refined_type [ ( "->" | "→" ) type ] ;
refined_type  = optional_type [ ( ">" | ">=" | "≥" | "<" | "<=" | "≤" ) signed_number
                              | ( "!=" | "≠" ) "0" | ( "in" | "∈" ) interval ] ;
interval      = signed_number between signed_number
              | signed_number from
              | upto signed_number ;
optional_type = atom_type [ "?" ] ;
atom_type     = Ident [ "<" type_arg { "," type_arg } [ "," ] ">" ] | ident
              | "[" type "]"
              | "{" [ field_type { "," field_type } [ "," [ "..." ident ] ] | "..." ident ] "}"
              | "(" type { "," type } [ "," ] ")" ;
type_arg      = type | string ;

(* literal, numeric_literal, string, ident, Ident and newline are lexical
   tokens defined by the lexical rules and literal forms above. bare_ident
   is an unquoted value identifier; quoted_ident is a backtick-quoted name.
   ident admits either, subject to the surrounding context. *)
```

- `T?` and `Option<T>` denote the same type; `rupam fmt` writes `T?`.
  Nested options flatten. `Float? > 0` refines present values.
- In contextual type arguments (`schema =`, `types =`, `as_enum(x, E)`),
  parse a type rather than a value expression. A type alias, generic or not,
  is accepted wherever the type it names is: `type Visit = {id: Int, age: Int?}`
  makes `schema = Visit` mean `schema = {id: Int, age: Int?}`, and
  `Table<Visit>` mean `Table<{id: Int, age: Int?}>`. `type_arg_name` lists the
  argument names parsed this way; it is declared once, and `schema` is the
  only one implemented. `Table` constructs
  from a vector of records. Constructor and type names resolve in the type
  and constructor namespace; a constructor that several types declare is
  written with its type, `A.Yes`.
  Backtick names can denote constructors in constructor contexts. A nullary
  enum constructor may specify a distinct stored scalar with `= "value"`
  or a numeric or Boolean literal. All enum stored values have one primitive
  type, are distinct, and default to constructor names when omitted.
- `import helpers` and formulas using `~` are reserved for deferred features;
  using them now is an unsupported-feature diagnostic. Foreign signatures
  are supported as described in [Dialects](dialects.md#foreign-imports).
- `assert(condition, message)` in a block states what the rest of the block
  relies on. The condition is a Bool that is never missing, and the message a
  String. Where the condition is `FALSE`, checked execution stops with
  `assertion-failed` and the message; the rest of the block is not evaluated
  there. The checker uses the condition for the rest of the block, as it does
  in the first branch of an `if`. A target program does not contain it. On a
  column the condition is checked for each row, and the message cannot read a
  column yet. `assert` is an ordinary name everywhere else.
- Braces whose first item is a binding, a `set` or an `assert` are a block; other braces
  are a record. A `set` in a block applies to the items after it and to the
  block's result, and expires at the closing brace. When a block is the whole
  value of a binding, each of its bindings is a definition visible only to
  the rest of the block, evaluated once, and its result is the binding's
  value: so `f := { k := 0; fn(v) sum(v, missing = skip) + k }` defines `f`
  as a helper, generalised like `f(v) := ...`, and a local function in such a
  block is a helper too. `{x, y}` means `{x = x, y = y}`.
- A call with `_` arguments is a function of those holes, left to right:
  `round(_, 2)` is `fn(x) round(x, 2)`. Functions do not curry
  implicitly; `_` is the only partial application.
- `x |> f` applies `f` to `x`. In `x |> f(a)` the piped value is the first
  argument, and `x |> f(a, _)` fills the hole, so both are ordinary
  application. With several holes the piped value fills the first and the
  call stays a function of the rest, left to right: `x |> f(_, _)` is
  `fn(y) f(x, y)`. The piped expression is evaluated once.
- Positional arguments precede named arguments in ordinary calls; names resolve
  to parameters exactly. Verbs with output declarations may interleave named
  outputs (including backtick-quoted output names) and `across(...)` in their
  documented output positions;
  configuration arguments do not participate in sequential output evaluation. Duplicate, unknown and missing required arguments are errors.
  Defaults are pure expressions in the definition scope, evaluated in
  parameter order and able to refer to earlier parameters. Destructured
  parameters are positional only. Explicit ordinary arguments evaluate once in source order. Table-expression arguments use
  the substitution rules in [Tables](tables.md#column-names).
- `A -> B -> C` is a right-associated function type; `(A, B) -> C` is a
  two-argument signature in function annotation context.
- `$name` is a column and `^name` an outer binding (see [Tables](tables.md)).
  `^` between operands is exponentiation.

## Precedence

Tightest first:

1. call, field access, indexing
2. `^`, right-associative
3. unary `-`
4. `*` `/` `%`
5. `+` `-`
6. ranges (`..`, `..<`, `<..`, `<..<`), and `:` in column selectors
7. `??`, right-associative
8. comparisons, `~=`, `in` and `not in` (ordering comparisons chain; others are non-associative)
9. `not`
10. `and`
11. `or`
12. `~` (reserved)
13. `|>`
14. `fn`, `if`, `match`, `match?` (extend right)

`0 < x <= 10` chains: it means `0 < x and x <= 10` with `x` evaluated once.
A chain uses only `<`/`<=` or only `>`/`>=`; `a < b > c`, `a == b == c` and
chained `in` are parse errors, as are `-x^y` and `a ~ b ~ c`. The parser rejects
an unparenthesised power directly under unary minus even though the EBNF
recognises its token sequence; write `-(x^y)` or `(-x)^y`. `not x > 0` means
`not (x > 0)`. `revenue ?? 0.0 > 100.0` means `(revenue ?? 0.0) > 100.0`;
`a ?? b ?? c` means `a ?? (b ?? c)`. `x not in ys` means `not (x in ys)`.
`||` and `%in%` are not operators. End-of-file terminates a complete top-level item.

## Ranges and indexing

A bound is included unless a `<` next to the dots excludes it:

| Range | Interval |
| --- | --- |
| `a..b` | $[a, b]$ |
| `a..<b` | $[a, b)$ |
| `a<..b` | $(a, b]$ |
| `a<..<b` | $(a, b)$ |
| `a..` | $[a, \infty)$ |
| `a<..` | $(a, \infty)$ |
| `..b` | $(-\infty, b]$ |
| `..<b` | $(-\infty, b)$ |

- An `=` next to the dots marks an included bound explicitly: `a=..=b`,
  `a=..<b`, `a<..=b`, `a=..`, `a=..b` and `..=b` are the same ranges as
  their forms without `=`. `rupam fmt` keeps the spelling written. Types and
  diagnostics print the forms without `=`.
- As an expression, a range is the Int vector it denotes. Ranges never count
  down: `5..1` is empty, and `1..5 |> rev()` is `[5, 4, 3, 2, 1]`.
  `1..n-1` is `1..(n-1)`.
- Open ranges (`a..`, `a<..`, `..b`, `..<b`) appear only in patterns, indexing and refinements.
- A parameter annotated `Range`, as in `width(steps: Range) := steps.to - steps.from`, takes the ends of a range.
  It is a record with the fields `from` and `to`, the two ends, and `open_from` and `open_to`, which are `TRUE` where
  the range leaves that end out. Only a range written in the call gives it, or a `Range` parameter that is passed on.
  A name or any other expression that holds a vector is a `type-mismatch`. Everywhere else a range is a vector of
  Int.
- `...keys` in the parameters of a function is a pack: the arguments that the
  other parameters leave. In the body, `keys` is the vector of them, and
  `...keys` among the arguments of a call passes each of them on. For now a
  pack holds columns, and only a function that transforms a table takes one, at
  the end. Without a type, some of its columns may be named with `:=`. With a
  record type of any fields, as in `...names: {...new}`, each of them must be,
  and a column without a new name is a `wrong-arguments` error. The policies `missing =` and `group_missing =` of
  a call to such a function hold for its body. Any other use of `...keys` is an
  `unsupported-feature` error.
- `..` is only for ranges. The rest of a row type, a record pattern or a list
  pattern is `...`, as in `{station: a, ...r}` and `{name, ...}`.
- In a column selector, `a:b` is the columns from `a` to `b` in schema order,
  as in dplyr. Elsewhere `a:b` is an `r-range` error with the fix `a..b`.
- Inside a string slot, a top-level `::` outside a quoted identifier starts a
  format spec.
- Vectors index from 1. `x[end]` is the last element. `x[2..]`, `x[..<4]`
  and `x[2..end]` are slices. An index or slice outside the vector is an
  error. Tables have no positional indexing.

## Patterns

```text
group := match age {
  ..<18 => Child,
  18..<65 => Adult,
  65.. => Senior,
}

band := match bmi {
  ..<18.5 => Under,
  18.5..<25.0 => Healthy,
  25.0..<30.0 => Over,
  30.0.. => Obese,
}

match reading {
  Measured(v) if v < 0.0 => Invalid,
  Measured(v @ 0.0..1.0) => Calibrated(v),
  Measured(v) => Raw(v),
  Offline | Fault(_) => Unavailable,
}
```

- `match a, b { p, q => e }` matches several subjects at once; each arm has
  one pattern per subject.
- Patterns: `_`, names, literals except floats, ranges in interval notation
  (`a..b`, `a..<b`, `a<..b`, `a<..<b`, `a..`, `a<..`, `..b`, `..<b`);
  adjacent arms such as `..<18`,
  `18..<65`, `65..` cover a domain without gaps or overlap, constructors,
  `Some(v)` and `None` for options, vector heads with `...rest`
  (including `[...rest]`), records with optional `...`,
  alternatives, `@` bindings, guards.
- A binding or parameter without a fallback must have an irrefutable pattern
  for its inferred type.
- In a block, `pattern := e else fallback` makes the block `fallback` when the pattern does
  not match.
- `match? x { ... }` matches the present payload of one optional subject
  and is `None` when `x` is `None`; a branch that is itself optional does not
  nest. Ordinary `match` handles options explicitly.
- A `match` must be exhaustive over the subject's established domain: its
  type narrowed by refinements, validated contract bounds and flow facts (see
  [Types](types.md#refinement-aware-exhaustiveness)). Ranges that together cover every number are
  exhaustive. Signed numeric range endpoints are permitted; a standalone
  floating literal is not a pattern. Guards do not count toward exhaustiveness.
- Range arms must not overlap: `..3500` and `3500..` both contain `3500`
  and are rejected with `overlapping-patterns`. `nonexhaustive-match` names
  each uncovered interval or constructor, for example `3500..<3600`, never
  only `_`.

## Settings

`set missing = skip` and `set group_missing = keep` are lexical declarations
of analytical defaults, not bindings or mutable options. They apply to
subsequent items in the file, are captured by definitions that follow them
and are preserved by `:save`.

## Formatting

Consecutive `set` declarations form one block separated from adjacent
imports and bindings by a blank line; declarations are never reordered.

`rupam fmt` is canonical, idempotent and preserves comments and valid numeric
separator groupings. It preserves backtick quoting wherever removing it would
change argument classification (e.g. `` `missing` = none(x) `` in `mutate`).
It formats the program as written, before desugaring: `round(_, 2)` stays a
hole. Comment lines between items stay in place with their blank-line
grouping. Inside an item, a comment attaches to the nearest argument,
element, field, pipeline stage, `match` arm or block item: a comment on its
own line stays on its own line above that element, a comment at the end of a
line stays after the element and its `,` or `|>`, and a comment before a
closing bracket stays before it. A construct holding a comment is always
broken across lines. An item with a comment in any other position, such as
inside a binary expression, is kept as written.

Lines aim for 80 columns and indentation is two spaces. A pipeline that does
not fit on one line puts each stage on its own line, ending every line but
the last with `|>`. A call, list, tuple or record that does not fit puts one
element per line. A `match` puts one arm per line, each ending with `,`. A
block puts one item per line. A lambda whose body is a lambda parenthesizes
the body: `fn(f) (fn(x) f(x))`.
