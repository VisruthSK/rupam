# Constants that work everywhere

Milestone: 0.0.0-alpha.3. The author accepted every rule below on 30 December
2026. Nothing is built.

## Problem

Today a [constant](../spec/types.md#constants) is a literal, a name bound to
one, text interpolated from them, or a number the checker knows exactly. A
branch of `if`, an item of a list and a call to the program's own function are
not constants. Two things follow.

Programs that are certain to fail pass `rupam check`:

```rupam
levels := ["a", "b"]
levels[3]

n := length([1, 2, 3])
1 / (n - 3)

pct(x) := x / 100
sqrt(pct(5.0) - 1.0)
```

Programs whose value is plain to see are rejected as `needs-constant`:

```rupam
floor_date(d"2026-07-04", if (TRUE) "year" else "month")

formats := ["YYYY-MM-DD", "DD/MM/YYYY"]
parse_date("2026-07-04", formats[1])

unit(x) := "month"
floor_date(d"2026-07-04", unit(1))
```

## Rules

1. **An expression that uses no data is a constant.** This covers arithmetic,
   comparisons, `if`, `match`, lists, records, enum values, dates, times, text,
   and calls to library functions and the program's own functions with constant
   arguments. Data is anything read from a file, and anything computed from it.
   This replaces the rule that a branch is never a constant
   (`branch-is-not-constant`).
2. **A constant that is certain to fail is a static error,** with the diagnostic
   that checked execution gives, at the expression that fails. Evaluation is
   guarded as in the language, so a branch that is not taken reports nothing.
   A function body reports nothing until a call gives it constants, and then
   the error is at the call.
3. **Generated scripts keep the source expression.** `24 * 7` stays `24 * 7`.
   A constant's value is printed only where the target needs it, as with a
   `floor_date` unit today.
4. **`assert` with a constant condition is decided by the checker.** A false
   one is a static error with its message. A true one costs nothing.
5. **Two limits.** A `Float` result counts only if every target computes it
   exactly the same: `exp`, `log` and the like do not give constants. Evaluation
   stops after a fixed number of steps, the same on every machine; past it the
   expression is not a constant, and checking goes on. Table literals are not
   constants yet.

## Design

One evaluator in the compiler works on typed Core and returns a value, a
diagnostic, or "not a constant". It replaces `Infer.constant_value`, so there is
one rule for every place that needs a constant.

- It evaluates primitives only. Library functions are evaluated through their
  Rupam definitions, so each function that becomes a definition is covered with
  no work here. A primitive without a rule gives "not a constant".
- Its rules for a primitive must be those of the reference. Share the code of
  the scalar primitives with `reference/`, or generate both from one definition;
  do not write a second copy. The separate reference must remain an independent
  check of the backends.
- It uses exact `Int`, with the same overflow error as checked execution.
- Interval facts keep their own path. A constant is an extra source of facts,
  not a replacement.
- Values are cached with the binding, and invalidated with it.

Constant parameters stay as they are: a call gives them any constant under the
new rule.

## Order of work

1. The evaluator for literals, arithmetic, comparisons, `if`, `match`, lists and
   records, replacing `constant_value`. Active cases for the three rejected
   programs above.
2. Library definitions and the program's own functions, with a limit of 100,000
   steps, which the author approved on 1 January 2027.
3. Static errors for constants that are certain to fail, with cases for the
   three accepted programs above and for branches that are not taken.
4. `assert`, once it exists.

Each step updates [Constants](../spec/types.md#constants), its conformance
cases and the formal semantics in `formal/`.

## Verification

- Property: for a random closed expression, the evaluator either gives "not a
  constant" or agrees with the reference, value or diagnostic, bit for bit.
- Property: a program whose constants pass generates the same script as before.
- The step limit gives the same result on every platform.
- `foil` shows no regression in check time on the existing programs.

## To bring to the author

- An existing program that stops checking for a reason other than rule 2.
- A primitive whose targets disagree on an exact result.
