# Core names only primitives

**Status:** approved by the author on 2026-12-25. The
[first of its pull requests](#progress) is built. It continues
[A self-defining statistical language](self-defining-language.md).

## Core before and after

Before:

```ocaml
| Builtin of Prelude.row * expression list                 (* 46 constructors *)
| Reduce  of Prelude.reduction * decision * expression     (* 8 with one form for mean and sd *)
```

After:

```ocaml
| Primitive of Primitive.row * expression list             (* 8 constructors *)
| Reduce    of Primitive.reduction * decision * expression (* Fold, First, Last, Count *)
| Invoke    of Function.t * decision option * expression list
```

`Function.t` holds plain data and is compared by name. Its contents:

```ocaml
{ name : string
; meaning : Defined | External
; kind : Row | Vector | Reduction of { of_one_value : bool; reads_missing : bool }
; signature : Signature.scheme     (* includes "this argument is a constant Regex" *)
; facts : { domain; range; finite } (* externals only; a definition's come from its body *)
; exact : exact option             (* the rule for constant columns *)
; native : { r; tidypolars; polars; python : Template.t }
}
```

`Template.t` is a small typed tree with argument holes: call, method, namespace, option,
cast, binary and choice. Each backend has one function that turns it into its own syntax
tree. This is the one table of native names.

`Function.t` is abstract. The table builds each entry with a checked constructor, `defined`
or `external_`, which rejects a template that names an argument the signature lacks. Core
stores the value and never reads its contents. Backends call `Function.native host f`, and
the checker calls `Function.signature` and `Function.facts`. A public record would let any
module match on `name` again, which is what this change removes.

## What stays primitive

| | Stay | Leave |
|---|---|---|
| Row, 46 | `floor`, `round`, `some`, `days`, `months`, `map`, `keep`, `reduce` (8) | 38 |
| Reduction, 8 | the fold (`sum`, `prod`, `min`, `max`, `any`, `all`), `first`, `last`, `n` | `median`, `var`, `n_distinct`, `mean`, `sd` |

A primitive stays because the checker or evaluator must know its meaning: missingness
(`some`), the two rounding rules, the constructors of Duration and Period, functions that
bind a lambda, and reductions tied to groups or row order.

The 38 row constructors that leave:

- **Definitions with native names (13):** `none`, `abs`, `sign`, `pmin`, `pmax`, `ceiling`,
  `trunc`, the three units of `floor_date`, `wday`, `yday` and `length`.
- **Typed externals (25):** the rest.

`wday(d)` as `(d - d"2001-01-01") % 7 + 1` and `yday(d)` as `d - floor_date(d, "year") + 1`
gave the built-in results on every target for three dates. The checker accepts `length(x)`
as `reduce(x, 0, fn(n, v) n + 1)`.

| Externals | Why not a definition |
|---|---|
| `log2`, `log10` | Exactness. In R, `log(x) / log(2)` misses 424 of 2,001 powers of two, and `log(x) / log(10)` misses 333 of 601 powers of ten |
| `sqrt`, `round` with digits | Exactness. `x ^ 0.5` need not round as `sqrt` does, and `round(x * 100) / 100` rounds more than once |
| `exp`, `log` | Not expressible: no operation gives a limit or a series |
| `rev`, `sort`, `unique`, `seq` | Not expressible: nothing adds an element to a vector. A primitive that did would allow all four |
| `str_length`, `str_to_lower`, `str_to_upper`, `str_trim`, `str_starts`, `str_ends`, `str_detect`, `parse_*` | Not expressible: nothing reads the characters of a String, and case needs Unicode's tables |
| `hour`, `minute`, `second` | No operation found that takes a Time apart |
| `year`, `month`, `day` | Possible from the day count, in several lines of calendar arithmetic, which would be harder to read than an external |
| `absolute` | It reads the project's location, which is outside the language |

## Where signatures and facts come from

- **A definition:** both come from its body in `library.rp`, read once per process, as
  `mean` and `sd` do now.
- **An external:** both are declared in its entry. Only a few need facts: `sqrt` and the
  logarithms have a domain, `sqrt` and `exp` have a range, and `exp` can overflow.
- **The reference evaluator** runs a definition's body. An external has no body, so it also
  needs a meaning in `reference.ml`. Adding a definition touches `library.rp` and the table.
  Adding an external touches the table and the reference.

## Entries written out

An external:

```ocaml
external_ "sqrt"
  ~signature:(row [ float ] float)
  ~facts:{ domain = [ Nonnegative ]; range = Positive_when_argument_is; finite = Preserved }
  ~native:
    { r = call "sqrt" [ arg 0 ]              (* sqrt(x) *)
    ; tidypolars = call "sqrt" [ arg 0 ]     (* sqrt(x) *)
    ; polars = meth (arg 0) "sqrt" []        (* x.sqrt() *)
    ; python = call "math.sqrt" [ arg 0 ]    (* math.sqrt(x) *)
    }
```

A definition, whose signature and facts come from `abs(x) := if (x < 0) -x else x`:

```ocaml
defined "abs"
  ~native:
    { r = call "abs" [ arg 0 ]               (* abs(x) *)
    ; tidypolars = call "abs" [ arg 0 ]      (* abs(x) *)
    ; polars = meth (arg 0) "abs" []         (* x.abs() *)
    ; python = call "abs" [ arg 0 ]          (* abs(x) *)
    }
```

The longest expected is `parse_date_or_none`. Each host writes its constant format
differently, so a template needs two more kinds of hole, `strftime 1` and `pattern 1`. For
Polars and R:

```ocaml
{ polars =
    (let parsed =
       meth (attribute (arg 0) "str") "to_date"
         [ named "format" (strftime 1); named "strict" (bool false) ]
     in
     when_
       (equal (meth (attribute parsed "dt") "to_string" [ strftime 1 ]) (arg 0))
       parsed)
; r =
    call "as.Date"
      [ choose (call "grepl" [ pattern 1; arg 0 ]) (arg 0) missing_text
      ; named "format" (strftime 1)
      ]
; ...
}
```

The parsers that fail on bad text also differ between a session and a target program, so
their entries hold two templates for each host.

## Pull requests, in order

Externals come first: they need the new Core form, and definitions reuse it.

1. `Function.t`, `Template.t` and `Invoke`, with the externals that need nothing special:
   mathematics, text and date fields.
2. Externals with a constant argument or a vector: `str_detect`, `absolute`, `parse_*`,
   `round` with digits, `rev`, `sort`, `unique`, `seq`.
3. The thirteen definitions with native names.
4. `median`, `var`, `n_distinct`, `mean` and `sd` through `Invoke`; `Definition.t` goes.
   A test adds a library function and touches only `library.rp` and the table.
5. Derived verbs.

Each pull request compares types, diagnostics and generated code between the old and new
builds, measures checking time, and reports lines and matches on function names before and
after. Matching lines on
[VisruthSK/rupam#108](https://github.com/VisruthSK/rupam/pull/108): `prelude` 63, `reference`
50, `python_host` 40, `polars` 29, `dplyr` 27, `signature` 22, `builtins` 16, `fact` 13,
`r_host` 12, `checks` 5, `host` 3. The search is by word, so a few are unrelated uses of
`Var` or `Sequence`.

## Progress

1. **Built.** `Invoke` holds 17 externals: `sqrt`, `exp`, the three logarithms, six text
   functions and six date and time fields. `Template.t` is called `Host_code.t` in the code,
   because `lib/template.ml` already holds table functions. It needed one hole the plan did
   not have: r-tidypolars writes `str_starts` and `str_ends` as a regex, so `Matching`
   prints a regex for an argument's exact text. The matches on these 17 names fell from 117
   in 11 files to none. `lib` and `reference` grew by 345 lines, of which the form,
   its printers and the table are 323. The later pull requests reuse them.

## Settled decisions

The author settled these on 2026-12-25:

1. **One form for a library function:** `Invoke`, holding an abstract `Function.t`.
2. **Native code is a typed template**, not an OCaml function for each host. A function could
   not be printed, compared or checked.
3. **An external's meaning** stays in `reference.ml`.

Elegance is the measure, beside the counts:

- Everything about a function is read in one place, apart from its body in `library.rp` or
  its meaning in `reference.ml`.
- A template reads like the code it prints.
- Each pull request removes the old path it replaces.
- Generated code, types and diagnostics stay identical.
- Lines in `lib` fall over the whole stack.

A template that needs an escape to OCaml, a new primitive that programs can see, or a change
to generated code goes back to the author.
