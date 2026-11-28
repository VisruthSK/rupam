# Principal types for helpers

**Status:** Implemented in pull request 9, together with the
[helper-inference brief](helper-inference.md), for `0.0.0-alpha.2`. Shapes,
presence, scope emptiness and policy implicits are inferred by one solver
([Inference](../theory/inference.md)). Of design item 4, signatures show the
group scope and row order a helper needs; a row-domain index is planned with
guarded evaluation in `0.0.0-alpha.3` ([roadmap](../roadmap.md)). Results
that differ from the examples below: `x[1] / sum(x)` is
`([Number]) -> Float?`, more general than `([Float]) -> Float?` because `/`
promotes any number; the vector length builtin is `length`, not `size`; and
`center` is `(Column<Float>) -> Column<Float>`, because `mean` of a column
with no missing values is missing only when there are no rows
([Missing values](../spec/missing.md#results)).

## Objective

Every well-typed helper has one most general scheme, and every valid use of
the helper is an instance of it. An analyst can extract any expression into
a helper, or inline a helper call, without changing whether the program
checks or what it computes. Signatures say everything a caller must supply,
annotations only ever restrict, and the outcome of checking never depends on
the order in which subexpressions are visited.

Read first: `docs/spec/types.md` (Inference through Contextual requirements,
Shapes and lifting, Optional values), `docs/spec/missing.md` (Scope),
`docs/theory/coeffects.md`, `docs/briefs/helper-inference.md`, `AGENTS.md`.

## Where it stands

Pull request #9 checks each helper once and carries its missing-policy
requirements in its scheme, but three properties are decided by the checker
instead of being part of the type:

- **Roles.** A parameter becomes ordinary or deferred from the uses seen in
  its body, and the choice is frozen at the definition. There are no role
  variables, so `apply(f, x)` is role-generic only because calls substitute
  the argument into a copy of the body. A parameter with no constraining use
  defaults to ordinary.
- **Lifting.** Whether a vector or optional argument is mapped element by
  element is decided at each call, by comparing the argument with the
  instantiated parameter type (`elementwise`, `lifted` in `instance`). The
  answer can depend on unification order.
- **Presence.** Optionality is a constructor, `T?`, and the checker takes
  `T.present` of type variables during a definition. That loses the relation
  between an argument's presence and the result's (the `add_margin` bug fixed
  in #9 by typing `coalesce`'s first operand `T?`), and lifted optionality is
  recomputed in `reshape`.

Missing-policy requirements are stored next to the type, and whether one
applies is decided at the call by inspecting the argument. Both work, but
schemes are not principal: `x[1] / sum(x)` is rejected as ambiguous although
a vector satisfies every use, and `let f(xs) = sum(xs) + size(xs)` checks or
fails depending on which operand is elaborated first.

## Design

Make each of these a type-level index or constraint, and infer them with one
HM(X) solver: Hindley–Milner over a constraint domain that has principal
solutions (Odersky, Sulzmann and Wehr, *Type inference with constrained
types*, 1999).

1. **Shape index.** Every type is `T@s` with `s` one of `Scalar`, `Vector`,
   `Column`, or a shape variable. Elementwise operators and scalar builtins
   take the join: `(+) : n@s1, n@s2 -> n@(s1 ⊔ s2)`, where
   `Scalar ⊔ Column = Column` (broadcast) and `Scalar ⊔ Vector = Vector`.
   `Vector ⊔ Column` has no join: combining a materialised vector with a
   column is the row-domain error of [Tables](../spec/tables.md). Reductions
   take a collection, `mean : Coll s => Float^p@s -> Float?@Scalar`, where
   `Coll` holds only for `Vector` and `Column`. Indexing, ranges and list
   builtins require `Vector`; `n()` requires a table context. Lifting is now
   shape polymorphism, `square : ∀n s. Number n => n@s -> n@s`, with no rule
   at the call site.
2. **Presence index.** Every type also carries `p` in `{req, opt}` or a
   presence variable, with join `req ⊔ opt = opt`. Arithmetic propagates,
   `(+) : n^p, n^q -> n^(p ⊔ q)`; `coalesce : a^p, a^q -> a^q`; `some(x)` and
   `none(x)` take any presence; refinements after `filter(some(x))` set
   `p = req`. `T?` becomes display for `T^opt`. Lifting an optional argument
   through a function needs no rewriting: `square : n^p@s -> n^p@s`.
3. **Missing policy as an implicit parameter.** A reduction with no explicit
   policy adds the constraint `?missing ⊢ p`: if `p = opt`, a policy must be
   in scope. `missing =` on a call or verb binds the implicit, and a lexical
   `set missing` binds it at the definition, which is why such policies stay
   fixed. With `p = req` the constraint holds trivially. Constraints are
   collected when a scheme is instantiated, at the use site in the caller's
   context, so `apply(center, x)` carries `center`'s constraint without
   rank-N types (rule 3 of Contextual requirements). Implicit parameters keep
   principal types (Lewis, Shields, Meijer and Launchbury, 2000).
4. **Group scope, row domain and order** become further implicits or
   indices in the same solver: `?group` supplied by `by =`, a domain index on
   `Column` that stages and filters change, and an order requirement on
   positional reductions. These are listed for completeness; the shape,
   presence and policy parts land first.
5. **Numeric literals** stay a `Number n` constraint in schemes and default to
   `Int` only at a top-level binding or verb stage, as Haskell defaulting
   does, so defaulting never makes a scheme less general.
6. **Solving.** Unify types as today. Collect shape and presence inequalities
   and `Coll`, `Number`, `?missing` constraints. The index lattices are
   finite and `Coll` and `Number` are closed classes, so satisfiability is
   decidable; simplify by substituting forced variables and dropping
   entailed constraints. Generalise over variables not free in the
   environment, keeping the residual constraints in the scheme. An
   unsatisfiable set is a type error that names the uses that produced each
   conflicting constraint.
7. **Lowering reads the solution.** Core nodes carry solved indices instead
   of `C.shape` and ad hoc optionality; `reshape` reduces to choosing native
   forms from the solved shape and presence (`decide` for columnar matches,
   `Each` for vectors, `Lift` for optional scalars). The role-use tracking
   (`uses`, `collection_use`, `value_use`), `elementwise`, the lifted flags in
   `instance` and the `coalesce` presence fix are deleted.
8. **Display.** Simplify a scheme before showing it: instantiate shape and
   presence variables that appear once and positively, and print
   `n@Column` as `Column<n>` and `n^opt` as `n?`. `center` still shows as
   `(Column<Float>) -> Column<Float?>`, followed by its remaining
   requirements; `square` shows as `(Number) -> Number`. A parameter that
   must be a column or a vector shows as `Column<T>`, its annotation, for
   example `total : (Column<Float>) -> Float?`.

## Specification changes

- **Types, Parameters have contextual roles.** Roles are inferred as shape
  constraints. A parameter is ambiguous only when its constraints have no
  solution, which is then a type error naming the conflicting uses.
  `x[1] / sum(x)` is a vector function. `Value<T>`, `Column<T>` and `Key<T>`
  remain as annotations that fix the shape. `ambiguous-role` is reported only
  for an unsatisfiable shape.
- **Types, Shapes and lifting.** Lifting is shape and presence polymorphism;
  "lifting applies only where the argument's type does not already match the
  parameter's" becomes a consequence of the most general instance, not a
  rule.
- **Types, Inference.** State that schemes are principal for the core
  (types, shapes, presence, policy implicits), with the proof sketch in
  `docs/theory/` and the remaining extensions (refinements, table stages)
  still without a principality claim.
- **Theory.** Add the typing judgment for latent requirements through
  function values that `docs/theory/coeffects.md` lists as missing, as HM(X)
  with implicit parameters, and extend the Lean policy model to it.

## Done

- Every conformance case active after #9 still passes on every target.
- New expect tests show, for each, the scheme and that inline and extracted
  forms agree:
  - `x[1] / sum(x)` accepted as `([Float]) -> Float?` with no annotation;
  - `let f(xs) = sum(xs) + size(xs)` accepted in either operand order;
  - a genuine conflict (a range bound and a reduction on one parameter)
    rejected with both uses named;
  - `square` applied to a scalar, an optional scalar, a vector and an optional
    column, from one scheme;
  - `apply(center, value)` and `apply(square, value)` under
    `mutate(..., by = g)`.
- A property test generates helpers, checks each program in its inline and
  extracted forms, and requires the same verdict and, on the reference and
  both targets, the same values. It also checks each body with its operands
  in both orders and requires the same scheme.
- The differential suites agree on composed helpers as in #9.
- Signatures for the helpers in `core_test.ml` read no worse than today's.
- Checking a chain of n nested helpers stays O(n) elaborations.
- `scripts/dev check`, the Windows-native suite and CI green.
