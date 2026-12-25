# Inference with shape, presence and policy constraints

Helper schemes in Rupam are principal for a core of types, shapes, presence
and missing-policy implicits. This page gives the constraint domain, the
syntax-directed rules and a proof sketch. The checker in `lib/types.ml` and
`lib/elaborate.ml` implements these rules.
[Types, Contextual requirements](../spec/types.md#contextual-requirements)

## Constraint domain

A type is `τ@s^p`: a value type τ, a shape index `s` and a presence index
`p`.

| Index | Values | Order |
| --- | --- | --- |
| shape `s` | `Scalar`, `Vector`, `Column`, or a variable | `Scalar ≤ Vector`, `Scalar ≤ Column` |
| presence `p` | `req`, `opt`, or a variable | `req ≤ opt` |

`Vector ⊔ Column` is undefined: a materialised vector never lines up with a
table's rows. `[τ]` is `τ@Vector`, `Column<τ>` is `τ@Column` and `τ?` is
`τ^opt`.

A shape variable carries a domain, a subset of the three shapes. `Coll s`
restricts the domain to `{Vector, Column}`. Comparisons and equality range
over `{Scalar, Column}`, because a vector compares whole. A constraint set X
contains:

- equalities between types, solved by unification with rows;
- joins `s = s₁ ⊔ … ⊔ sₙ` and `p = p₁ ⊔ … ⊔ pₙ`;
- domain restrictions on shape variables, each recorded with the source
  span of the use that imposed it;
- selections `p = s ▷ (p_c, p_o)`: `p` is `p_c` when `s = Column` and `p_o`
  otherwise;
- `Number τ`, and joins `τ = τ₁ ⊔ … ⊔ τₙ` of number types, with `Int < Float`;
- the implicit `?missing ⊢ p` of each reduction without a policy.

## Rules

Γ is the lexical environment and ε a presence index, the emptiness of the
rows `e` is evaluated over: `opt` when there may be none, `req` when there
is at least one. The judgment is `Γ; ε ⊢ e : σ | C`, with C the latent
requirements. A node of shape `s` checks its children under
`s ▷ (req, ε)`: the entries of a column exist only over rows that exist.
Rules that do not mention ε pass it to their premises this way.

    Γ(x) = ∀ᾱ. X ⇒ σ         θ fresh for ᾱ
    ──────────────────────────────────────── Var
    Γ ⊢ x : θσ | θX

    Γ, x : σ₁ ⊢ e : σ₂ | C
    ──────────────────────────── Abs
    Γ ⊢ λx. e : σ₁ → σ₂ | ∅      (C becomes latent in the scheme)

    Γ ⊢ f : σ₁ → σ₂ | C₁    Γ ⊢ a : σ₁' | C₂    σ₁' ≤ σ₁
    ──────────────────────────────────────────────────── App
    Γ ⊢ f a : σ₂ | C₁ ∪ C₂ ∪ latent(f)

    Γ ⊢ a : τ₁@s₁^p₁   Γ ⊢ b : τ₂@s₂^p₂   Number τ₁   Number τ₂
    ──────────────────────────────────────────────────────────── Pointwise
    Γ ⊢ a + b : (τ₁ ⊔ τ₂)@(s₁ ⊔ s₂)^(p₁ ⊔ p₂)

    Γ; ε ⊢ a : τ@s^p     Coll s     no explicit policy
    ──────────────────────────────────────────────────────── Reduce
    Γ; ε ⊢ mean(a) : Float@Scalar^(p ⊔ s ▷ (ε, opt)) | {?missing ⊢ p}

    Γ ⊢ e : σ | C     ᾱ = ftv(σ, C) ∖ ftv(Γ)
    ─────────────────────────────────────────── Gen
    Γ ⊢ let f = e : ∀ᾱ. C ⇒ σ

Subsumption `σ' ≤ σ` at an argument equates shapes and value types and
orders presence, `p' ≤ p`, so a required value may be passed where an
optional one is accepted. A single value is never reinterpreted as a
collection, so a reduction of an expression that depends on no column or
vector is rejected whether it is written inline or reached through a
helper.

`mean` over a column with no missing values is missing only when there are
no rows, so its presence is the emptiness ε; over a vector, which may be
empty, it is `opt`. `var` and `sd` need two present values and are always
`opt`. A pooled `summarize` checks its measures under `ε = opt`; a grouped
verb, `mutate`, `filter` and `arrange` under `ε = req`, because a group
from `by =` always has rows and a row-wise expression is evaluated only for
rows that exist. In `mean(x - mean(x))` the inner `mean` is checked under
`Column ▷ (req, ε) = req`, so `x - mean(x)` has present entries and the
outer `mean` needs no policy, while the outer result is still `opt` in a
pooled summary. A helper's body is checked under a fresh ε that becomes an
implicit of its scheme, like a missing policy, and each call joins it with
the caller's.

`?missing ⊢ p` holds trivially when `p = req`. `missing =` on a call or
verb, or a lexical `set missing`, binds the implicit. A requirement whose
presence variable is free in a helper body stays in the helper's scheme, and
the Var rule instantiates it at each use. That use is in the caller's
context, so `apply(center, x)` carries `center`'s requirement without rank-N
types (Lewis, Shields, Meijer and Launchbury, *Implicit parameters*, 2000).
A requirement still open at a top-level binding or verb is an error at the
outermost helper call.

## Solving

Unification is ordinary first-order unification over value types and rows.
When it meets a shape or presence variable, it binds the variable instead of
the structure. `Shaped(s, τ)` against `[τ']` sets `s = Vector` when the
domain of `s` allows it, otherwise `s = Scalar` with `τ = [τ']`. Joins and
domains propagate to a fixpoint:

- an operand with a collection shape fixes the result to that shape and
  restricts every other operand to `{Scalar, k}`;
- if every operand is `Scalar`, so is the result; if one operand remains
  free, the result is that operand;
- a `Scalar` result forces every operand to `Scalar`;
- an `opt` operand makes the result `opt`; if every operand is `req`, so is
  the result; a `req` result forces every operand to `req`;
- a selection whose shape is known, or whose domain excludes `Column`,
  identifies `p` with the chosen branch; one whose branches are equal and
  known fixes `p` to that value. Otherwise it waits for its shape;
- a `Float` operand makes a number join `Float`; if every operand is `Int`, so
  is the result; an `Int` result forces every operand to `Int`.

An empty domain is a type error naming the two recorded uses whose domains
do not meet, so `f(n) := sum(1..n) + sum(n)` reports the range bound
and the reduction. Generalisation quantifies over the free type, number, shape and
presence variables of the body. It also quantifies over every variable
connected to them by an unsolved join or selection, keeping those in the
scheme. Instantiation copies them with fresh variables.

A helper's scheme is simplified before it is generalised, so that a chain of
helpers does not carry every callee's presence variables. Both steps identify
two presence variables:

- If `p = s ▷ (p_c, q)` and `q = s ▷ (p_c, r)`, then `p = q`. When `s = Column`
  both are `p_c`; otherwise `p` is `q`. Every solution satisfies this equation.
- If `p` is in neither the helper's type, its emptiness implicit nor its
  requirements, and the only constraints on it are one lower bound `q ≤ p` and
  upper bounds `p ≤ rᵢ`, then `p = q`. A choice of the other variables extends
  to `p` exactly when `q ≤ rᵢ` for each `i`, and then `p = q` is the least such
  choice, the one defaulting takes.

The constraint on the variables a call can reach therefore has the same
solutions before and after, so the same calls check, with the same types.
An operand of a join `r = p ⊔ q` that is not a bound stays, because
`r = opt` with `q = req` would require `p = opt`.

An integer literal takes the number type of the operand beside it, so it adds
no join. Numeric literals keep their `Number` constraint in schemes and default to
`Int` only at a top-level binding. At a top-level binding, free presence
variables default to `req` and free shape variables to the least shape their
domain allows. Both are the least solution, so defaulting never makes a
scheme less general.

## Principality

Odersky, Sulzmann and Wehr (*Type inference with constrained types*, 1999)
show that HM(X) has principal types whenever the constraint system X is
regular and every satisfiable constraint has a most general solution. The
domain above meets both conditions:

1. **Finite lattices.** Shapes, presences and number types take values in
   finite sets, so
   satisfiability of joins, selections and domains is decidable by
   propagation. The propagation rules only narrow domains or identify
   variables, so they reach a fixpoint. A satisfiable set's residue, the
   joins with two or more free operands and the selections on a free shape
   whose domain contains `Column`, is entailed by every solution of the
   original set. This gives the most general solution.
2. **Closed classes.** `Number` has two instances and `Coll` two shapes, and
   neither class has user instances, so entailment is decidable.
3. **Implicit parameters** preserve principal types (Lewis et al., §5): a
   requirement is a constraint on a presence variable and is generalised and
   instantiated with it.
4. **Unification modulo `[τ] = τ@Vector`.** Unifying `Shaped(s, a)` with
   `[b]` has the unifiers `s = Vector, a = b` and `s = Scalar, a = [b]`.
   Both denote the same type when the domain of `s` contains `Vector`, so
   the first is most general modulo this equation. When the domain excludes
   `Vector`, only the second exists.

Propagation is confluent: each rule depends only on the current set of
constraints, not on the order in which they were added. The scheme of a
helper is therefore independent of the order in which its body is checked.
The unit tests check `sum(xs) + size(xs)` in both orders, and the property
test `helpers check in either operand order` checks generated bodies the
same way.

## Extraction

Let `e[a/x]` be inlining, and let extraction be a block that binds
`f(x) := e` and returns `f(a)`. If both are well-typed, the instance of
`f`'s principal scheme at `a` is the type of `e[a/x]`, because the Var and App rules compose substitution with
instantiation. The policy decisions are the same in both forms: a
requirement that was latent in `f` is decided at the call, in the same
context where the inlined reduction is decided. The Lean model proves this
for the policy fragment ([Implicit.lean](../../formal/Rupam/Implicit.lean)).
The emptiness implicit composes the same way: a helper's ε is joined with
the caller's at the call, where the inlined body would be checked. The Lean
model does not cover it yet.
`test/differential` checks the full checker by generating helpers and
requiring the same verdict and the same values in both forms.

Lexical binding identity, stage-relative column resolution and guarded
evaluation are hygienic by construction: helper bodies are elaborated once
against their definition environment, and calls substitute elaborated
arguments rather than syntax. Refinements and table stages are outside the
principality claim.
