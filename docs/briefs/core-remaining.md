# Core: what is left

Work that remains after [stack 99](https://github.com/VisruthSK/rupam/stack/99),
which completes roadmap items 5 to 8 of alpha.3 for expressions and tables.
Each section can be its own pull request.

## Check the remaining forms

`Core.violation` in `lib/core.ml` checks a solved node when it is built. It
does not yet check these:

| Form | Missing rule |
| --- | --- |
| `Builtin` | arguments and result fit the function's declared signature |
| `Reduce`, except `any` and `all` | input type, and result type for each reduction |
| `Window` | input, default and order types, and result type |
| `Convert` | only the conversions the language allows |
| `Construct` | arguments fit the variant's constructor |
| `Foreign` | arguments and result fit the host module's declaration |
| `Match` | each pattern fits the subject's type |
| `Variable` | the type is the one its binder gives it |
| `Element` | the result is the type of an item |
| `Member` | the value and the items have one type |
| `Binary` | arithmetic on dates and strings, and the result of `/`, `%` and `^` |

`TransformIR.violation` checks the schema's names, that filters and validations
take a `Bool`, and that the columns of one stage have the same rows. It does
not check the types in the schema, join keys, or that a column exists in its
stage.

Take signatures from the declarations the checker already uses. Do not write a
second table. A variable's rule needs the binders in scope, so it belongs in
one pass over the finished program and not in the constructor.

Verification: a unit test for each rule that refuses a bad node, no violation
over the conformance fixtures on every target, and identical generated code.
Integration tests are required, because they caught a wrong rule for
`absolute` that no fixture covers.

## `match` on a group's value

`t |> summarise(y := match sum(a) { 0 => 0, _ => 1 })` is
`unsupported-feature` on Polars and dplyr, because `Lower` turns a `match` into
`if`s only when its subject is a column. Lower it for a group's value too.

`Checks.into` gives a match arm all the rows of the `match`. That is correct
now, because a `match` over a column is already `if`s when it is checked.
Confirm it still is after this change, with an arm that would overflow if it
ran.

## Author decision: what an arm after a literal knows

These two helpers mean the same thing, and only the first accepts `f(0)`:

```
f(x) := if (x == 0) 0.0 else 10 / x
f(x) := match x { 0 => 0.0, n => 10 / n }
```

The second is `refinement-required`. The
[specification](../spec/types.md#sign-interval-and-presence-refinements) lets
an arm know the complement of an earlier half-line arm, and says nothing about
an earlier literal arm.

- Let an arm after an unguarded literal arm know that the subject is not that
  literal, as the `else` of `if (x == 0)` does.
- Keep the rule. Authors write `if`, or a guard on the arm.

I recommend the first. It accepts more programs and rejects none.

## Cost of checking

The benchmark jobs measured `check-long` 6.9% slower for the checker's own
draft ([95](https://github.com/VisruthSK/rupam/pull/95)), and 3.5% and 6.3%
slower in two runs for the checked constructors
([98](https://github.com/VisruthSK/rupam/pull/98)). `check-csv-cold` varied too
much between runs to tell. Profile a native build before changing anything.
Measure how much of the time goes to lowering, to `violation`, and to rebuilding
nodes that are checked again.

## Later releases

- GraphIR and ModelIR implement `Core.GRAMMAR` when they are built.
- The Lean model gains active rows, row domains and the constructor rules with
  the alpha.4 formal semantics.
- The verified kernel (roadmap item 9) needs its design settled first. These
  rules are its starting point.
