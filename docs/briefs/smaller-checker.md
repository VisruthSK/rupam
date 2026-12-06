# A smaller checker

**Status:** Proposed for `0.0.0-alpha.2`, after pull request 9 merges. Apart
from `[T]?` (see Specification changes) it changes no semantics.

## Objective

Pull request 9 checks helpers correctly, but it states several rules more
than once. After it, `lib/elaborate.ml`, `lib/types.ml` and `lib/scope.ml`
are 3,624 lines, against 2,082 on `main`. Each rule below should exist once,
so the checker becomes much smaller with the same behaviour.

Read first: `docs/spec/types.md` (Inference core through Optional values),
`docs/spec/missing.md`, `docs/theory/inference.md`,
`docs/briefs/principal-helper-types.md`, `AGENTS.md`.

## Where it stands

Six things are written twice or more:

1. **Two index solvers.** Shape and presence each have their own variable
   state, join record, settle, merge, narrow or set function and attach
   function. `generalize_over` and `instantiation` walk them separately,
   and `select` is a third constraint stitched across both. About 420 lines
   of `types.ml`.
2. **Two type representations.** `Option`, `List` and `Column` mean the same
   as `Maybe` and `Shaped` with a known index. `repr` converts between them,
   `unify` has nine cases relating them, `parts` and `assemble` translate,
   and `optional`, `present`, `is_optional` and `element` walk both.
3. **The pointwise rule, twice.** Inference builds result types by hand at
   12 `T.assemble` sites, each joining shapes and presences itself. Lowering
   then has a case per node kind in `lower` that rebuilds the same operand
   lists for `pointwise`.
4. **Three requirement mechanisms.**
   - Missing policies: `requirement`, `require`, `instance`, `resolve_pending`
     and `discharge`.
   - Row order: `Verbs.ordered` scans Core for positional reductions.
   - Group scope: `Scope.reduced` scans the helper body.

   The dependencies of a reduction on parameters are computed twice, by
   `depends` and by `Scope.reduced`.
5. **Three helper call paths.**
   - Inlined instances: `instance`, `freshen`, `replace` and `discharge`.
   - Helpers emitted as host functions: `compiled`, `call_shared` and
     `lifts_over_*`.
   - Helpers passed as values: `expanded`, plus the `contextual` check in
     `finish`.
6. **Four ways to demand a present value.** `if` and guards
   (`missing_condition`), positions (`position`), arguments (`pass`) and
   empty scopes (`empty_rows`) each test presence and pick a diagnostic in
   their own way.

## Design

1. **One index solver.** An index variable has a domain, the uses that
   narrowed it, and the constraints that mention it. Constraints are data,
   either `Join (into, from)` or `Select (into, by, column, other)`, so
   narrowing, merging, settling, generalisation and instantiation are each
   written once. Shapes and presences are two lattices given to the same
   solver: shapes with `Vector ⊔ Column` undefined, and presence the chain
   `req < opt`. `Select` is an ordinary constraint whose `by` is a shape
   index.
2. **One representation.** A value type is a base type (Int, Float, a
   variable, a record and so on) with a shape index and a presence index.
   The `Option`, `List`, `Column`, `Shaped` and `Maybe` constructors go
   away. `[τ]`, `Column<τ>` and `τ?` become notation for known indices, and
   `repr` only follows links. `optional`, `element` and `is_optional` keep
   their signatures as views, so the backends do not change.
   - Every value type is the triple; there is no bare `Int`. Type variables
     range over bases.
   - A single value holding a whole vector has the base `Nested`, so `[τ]?`
     is a scalar, optional `Nested [τ]`. Vectors of vectors use the same
     base and are not otherwise exposed.
   - A known index is immutable and keeps the uses that fixed it as its
     origin; a free index collects uses; a conflict cites both sides.
3. **One pointwise rule.** `Terms.pointwise operands value` returns the
   result type: the join of the operands' shapes and presences. Every
   pointwise construct calls it. `Terms.operands : C.expr -> (operand list *
   (C.expr list -> C.node)) option` is the one operand view, and lowering
   lifts through it with one rule instead of one case per node kind. An
   operand says whether it lifts over vectors and whether a missing value
   lifts. Those facts come from `row_signature` and `vector_operator` in
   `Terms`, so the view lives there rather than in Core.
4. **One requirement.** A requirement has a kind (`Policy`, `Order` or
   `Group`), the index it inspects, the parameters it depends on, its
   origin, and the call it came through. Every kind is latent in a helper's
   scheme, instantiated at each call and resolved at the verb, the way
   missing policies are now.
   - **Order** replaces the Core scan in `Verbs.ordered`.
   - **Group** is recorded for every reduction of a column parameter and
     always discharges. Signatures read it.

   `Scope.needs` then renders requirements only, and parameter dependencies
   are computed once, in `depends`.

   Scope emptiness stays a presence index in the checking context. Making
   it a requirement would need a third presence value between required and
   optional. Every reader of presence would then have to handle it:
   `is_optional`, display, policy decisions, verb schemas and the backends.
   Every site that forces presence would also have to record it, including
   `unify`, which cannot record requirements. That trade removes little
   code and spreads the rule across the checker.
5. **One call path.** A call stays `Call { helper; args; body }` in Core
   until lowering. For a helper that is not shared, `body` is the
   instantiated body with its requirement decisions discharged, so checks
   during inference still see the reductions inside it. Lowering is the one
   place that chooses: it applies the host function to a shared helper,
   lifting over columnar arguments, and inlines the body otherwise. Whether
   a helper is shared is still decided once, at its definition, so the
   generated code does not change. A helper passed as a value is a `Call`
   whose arguments are its fresh parameters, inside a lambda.
6. **One demand.** `demand ~reason span index` marks an index as needing a
   present value. Its reason (condition, guard, position or argument)
   chooses the message: the reason's own diagnostic when the value can be
   missing in its data, and `empty-rows`, pointing at the reduction, when
   it is missing only because its scope may have no rows.
7. **One closing walk.** `finish` defaults, resolves requirements, then
   lowers and settles in a single walk over solved Core, instead of a
   `lower` pass followed by a `settle` pass.

## Order of work

Each step keeps every suite green and is its own commit: the representation
(2), the solver (1), the pointwise rule (3), requirements (4), the call
path (5), demands (6), and the closing walk (7). Steps 2 and 1 remove the
most code.

## Specification changes

One: `[T]?` is a whole vector or `None`, as `T?` already reads, and `[T?]`
is a vector whose items may be `None` (C166, C167). The checker used to read
`[T]?` as `[T?]`. Everything else that checks, what each target computes and
the rules in `docs/theory/inference.md` are unchanged.

## Done

- Every unit, cram, conformance, integration, differential and target test
  passes with no expected output changed apart from the `[T]?` cases, on
  Linux and native Windows, and
  CI is green.
- `Types.t` has no `Option`, `List`, `Column`, `Shaped` or `Maybe`
  constructor. There is one `requirement` type, one helper call node and
  one demand function.
- `Scope.needs` and the row-order check read requirements and scan no Core.

## Implemented

Pull request 12 also splits the checker into modules, as step 1 of
[one definition per rule](language-core.md) plans: `Solve`, `Types`,
`Infer`, `Pattern`, `Source`, `Helper`, `Lower` and `Elaborate`. A helper's
body is instantiated in one place (`Helper.body`) for inlining and for
lowering shared helpers, and a missing policy is parsed in one place
(`Terms.policy`).
