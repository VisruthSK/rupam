# Coeffects

Contextual requirements (missing policies, grouping, observation order) are
coeffects: demands an expression places on its context, recorded in C and
discharged at consumption sites. A helper's scheme carries its unresolved
requirements. An unresolved missing policy takes the first available policy
from the helper call, the enclosing verb, and the caller's lexical default.
Explicit and lexical policies captured in the definition stay fixed. The
policy requirement only needs a supply when the reduced input can be
missing. [Missing values, Scope](../spec/missing.md#scope)

The implicit-parameter example in the coeffects papers separates the
requirements available at a function's definition from those left for the
caller. The 2014 calculus also distinguishes whole-context requirements from
annotations on individual variables. In Rupam, a missing policy is supplied
by the analytical context, and each decision point can fix its policy
lexically. The spec determines which policies stay fixed and the priority
of the remaining sources. [ICALP 2013, §§1–2](https://tomasp.net/academic/papers/coeffects/coeffects-icalp.pdf)
· [ICFP 2014, §§2.4, 3.5, 4.2](https://www.doc.ic.ac.uk/~dorchard/publ/coeffects-icfp14.pdf)
· [Implicit Parameters, §§2–3](https://launchbury.blog/wp-content/uploads/2019/01/implicit-paramters.pdf)
· [Missing values, Scope](../spec/missing.md#scope)

The Lean judgment `DischargesPolicy context demand policy` describes the
four ways to resolve one decision point. Its soundness and completeness
proofs connect the judgment to the executable resolver. A separate proof
shows that filling a demand from two contexts in order is equivalent to
filling it from their first available policy. Grouping and reductions
resolve independently, so a group-specific override leaves reduction policy
selection unchanged. [Lean policy model](../../formal/Rupam/Policy.lean)

## Checked calculus

The judgment `Γ ⊢ e : τ ▷ C` gives a term its lexical types, result type,
and immediate requirements. The contextual arrow `A →[L] B` places the
body's requirements `L` on its applications. The following rules describe
the Lean constructors.

- A lexical reference has the type of its slot and an empty immediate list.
- If `Γ, x : A ⊢ e : B ▷ L`, then
  `Γ ⊢ fn(x) => e : A →[L] B ▷ []`. Forming the function needs no supply.
- If `Γ ⊢ f : A →[L] B ▷ F` and `Γ ⊢ a : A ▷ A₀`, then
  `Γ ⊢ f(a) : B ▷ (F ++ A₀ ++ L)`. Passing a function as a value keeps the
  latent list on its arrow.
- Consumption checks the immediate list against a scope, a missing-policy
  environment, and an optional order witness. A group carries its ordered
  positions in a specific row domain. A domain requirement compares the
  domain identity, and a group that needs order requires an order witness.
  Vectors have their positional order.

Satisfaction depends on membership, so repeating a requirement leaves
satisfaction unchanged. The executable check keeps list order to select the
first unavailable requirement. Abstraction and application interpret a
contextual arrow as a function taking evidence for its latent list and an
argument. A guarded calculation receives an active mask at execution.
Discharge still checks the statically required list, including both branches.
[Requirement checking](../../formal/Rupam/Context.lean) · [Higher-order terms](../../formal/Rupam/HigherOrder.lean)

`ContextElaborates.coherent` and `ContextualSource.infer_rejects_iff`
characterize the deterministic checker for resolved, annotated contextual
source. `ContextElaborates.core_preserves_source` connects those rules to Core.
`ContextElaborates.inlining_preserves_source` proves that inlining an
argument with no immediate requirements preserves the source result and
failed discharge. `ContextTerm.eta_expansion` proves that wrapping an
available function in a forwarding lambda preserves its latent interface
and calls.
[Context inference](../../formal/Rupam/ContextInference.lean) · [Source semantics](../../formal/Rupam/SourceSemantics.lean) · [Substitution](../../formal/Rupam/Substitution.lean)

`ContextTerm.eval_related` compares two executions at the same scope.
Related lexical inputs and equal policy decisions for the immediate
requirements give related results. For calculations, this is equality at
every active mask, including failures. For function results the theorem
compares calls with related arguments and matching latent policy decisions.
`ContextTerm.run_related` additionally preserves the reported requirement
when both contexts have the same availability for each immediate demand.
A context change may supply different order proof objects for the same
ordered positions. `ContextElaborates.link_uses_preserves_inlining` composes
inlining with stage-relative field resolution for a checked call.
`AnalyticalPipeline.elimination_preserves_execution` extends selective
linking to finite checked pipelines, including their masks, results and
failures.
[Higher-order terms](../../formal/Rupam/HigherOrder.lean) · [Selective linking](../../formal/Rupam/SelectiveLinking.lean) · [Pipeline preservation](../../formal/Rupam/AnalyticalPipeline.lean)

## Correspondence with the compiler

At `origin/main` revision `6cd1384`, `Elaborate.helper` generalises a type
together with indices of its requirements and stores a requirement ledger
on the helper. `Infer.instance` copies the scheme and invokes
`Requirement.instantiate` on the helper body. The ledger records reductions,
where they arise, and which parameters they depend on. The checker
specialises higher-order calls to the supplied helper; ordinary runtime
arrows in `Types` carry parameter and result types. The Lean contextual
arrow makes latent evidence explicit in the model.
[Elaboration](https://github.com/VisruthSK/rupam/blob/6cd1384ce38f03aca786a14bb3235f45fc375924/lib/elaborate.ml#L90) · [Inference](https://github.com/VisruthSK/rupam/blob/6cd1384ce38f03aca786a14bb3235f45fc375924/lib/infer.ml#L883) · [Requirement ledger](https://github.com/VisruthSK/rupam/blob/6cd1384ce38f03aca786a14bb3235f45fc375924/lib/requirement.ml)

The presence-sensitive policy model from the helper checker change proves
that nested calls and inlining choose the same policy decisions when the
inlined arguments themselves have no policy requirements.
`Term.decide_accepts_iff` connects its required/optional test to contextual
discharge. C100 and C101 exercise capture, inheritance and higher-order
forwarding. C110, C119, C123 and C124 exercise guarded grouping and
forwarding under demand.
[Implicit parameters](../../formal/Rupam/Implicit.lean) · [Lean fixtures](../../formal/Fixtures.lean)

The checked theorems begin after roles, alignment, and the applicable
presence cases are established. The qualified residual calculus proves
principality for its modeled constraints. A proof relating those constraints
to the OCaml solver, an extraction theorem combining eager ordinary argument
evaluation with deferred arguments, and preservation through compiler
lowering remain open.
[Qualified inference](specification-map.md#unified-qualified-inference) · [Formalization milestones](formalization.md)
