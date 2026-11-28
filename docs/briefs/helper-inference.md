# Infer helpers once, with their requirements in their types

**Status:** Implemented in pull request 9, whose
[principal types](principal-helper-types.md) replace the parameter roles
described below with shape and presence indices. Helpers whose bodies pipe a
table through verbs keep the substitution semantics of
[Tables](../spec/tables.md#column-names) and are still checked at each call;
row-domain requirements are planned for `0.0.0-alpha.3`, after guarded
evaluation.

## Objective

Analysts write small helpers and compose them: `center`, then `pearson` built
from `center`, `sum` and `sqrt`, used pooled and per group. Every such helper
must check once at its definition, show an honest signature, and be checked
at each call against what the call's context supplies, exactly as
`docs/spec/types.md` (inference rules, Contextual requirements) specifies.
Nothing about evaluation changes: a helper used in `summarize(..., by = g)`
still runs per group, as if its body were written inline.

Read first: `docs/spec/types.md` (from "Parameters have contextual roles"
through "Contextual requirements"), `docs/spec/stdlib.md` (Reductions,
Transforms), `docs/spec/missing.md`, `AGENTS.md`.

## Where it stands

`function_` in `lib/elaborate.ml` elaborates a helper's body as an ordinary
function and, if that raises `column-required` or `missing-policy-required`,
retries it as a contextual helper with columnar parameters. A contextual
helper keeps its syntax as a template and is re-elaborated, inlined, at every
call with the caller's context. Consequences:

- Semantics are chosen by which error the first attempt happens to raise,
  the opposite of rule 6 ("Do not choose a meaning based on host evaluation"
  or by trial).
- Requirements are never in the type. `:type center` shows a value-shaped
  signature (C162 is pending); a higher-order helper cannot pass a function's
  requirements through (C101); a nested reduction in a helper of a helper is
  not guaranteed to stay in group scope (C62).
- Diagnostics point into the helper's body instead of the call that failed
  to supply the requirement.
- Each call re-elaborates the whole body, recursively through nested helpers,
  so checking cost grows with nesting depth instead of being paid once per
  definition.

Pull request 8 fixed two symptoms within this design: column-shaped block
`let`s now stay columns, and the contextual definition is checked under a
provisional missing policy. `test/integration/helpers.t` (Pearson on
penguins, both targets) must keep passing.

## Design

Implement the spec's rules directly, replacing the retry:

1. **One elaboration per definition.** Elaborate a helper's body once with
   fresh variables for each parameter's role (value, deferred column
   expression, key, selector), shape, scope, missing policy, row domain and
   order. Consumption sites constrain them: a reduction requires a deferred
   column in group scope; an ordinary operator accepts either and broadcasts
   a scalar; a key position requires a name.
2. **Requirements are part of the scheme.** Requirements arising from
   parameters become the function's latent requirements (abstraction rule)
   and are generalised with the type. Requirements from captured bindings
   stay with the defining context.
3. **Instantiate at calls.** A call instantiates the scheme with fresh
   requirement variables and adds them to the call (application rule). A
   function-typed parameter contributes the requirements of the function
   passed for it, so `apply(f, x)` is generic in them, with no rank-N types.
4. **Discharge at verbs.** `by =` supplies group scope, `missing =` and
   lexical defaults supply policies, the stage supplies row domain and order.
   An unresolved requirement at a verb stage or top-level binding is an error
   at that site, naming the helper call and, as a secondary location, the use
   in the helper's body that created it.
5. **Ambiguity is an error, not a guess.** A parameter needing both a value
   and a deferred column is rejected with the split-parameter diagnostic, or
   accepted with a `Value<T>` / `Column<T>` / `Key<T>` / `Selector`
   annotation (C101).
6. **Display the truth.** `:type center` shows
   `center : (Column<Float>) -> Column<Float?>` (C162), and requirements
   appear in hover and completion from the same scheme.
7. **Lowering is separate.** Core may still inline helper bodies or emit
   shared definitions per backend; that choice must not affect inference.
   Lowering uses the instantiated, discharged requirements, never re-infers.

Numeric promotion belongs to the same scheme: `let f(x) = x * m` with
`let m = 3` is `(Number) -> Number` (C160), and `Number` is an annotation
(C161). Vectors lift through helpers and operators with a length check and no
recycling (C165, C37).

## Done

- C62, C101, C160, C161, C162, C165 and C37 move from pending to active and
  pass on every target; no active case regresses.
- `helpers.t` passes, with the missing-policy diagnostic pointing at the
  `pearson(...)` call.
- New expect tests for: a helper of a helper of a helper used pooled and per
  group; a higher-order `apply(center, x)` under `mutate(..., by = g)`; a
  mixed-role parameter rejected, then accepted with an annotation; `:type`
  output for each.
- The differential suites against the reference evaluator agree on generated
  programs that compose helpers.
- Checking a chain of n nested helpers costs O(n) elaborations, measured.
- `scripts/dev check`, the Windows-native suite and CI green.
