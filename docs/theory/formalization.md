# Formalizing Rupam

The [language spec](../spec/README.md) defines the semantics. Lean checks the
model and proofs. The [metatheory register](metatheory.md) records which
theorems hold today and states the fragment each theorem covers.
The [specification map](specification-map.md) tracks coverage by spec chapter.

## 1. Source inference and lifting

Connect the source judgments to one checked Core. Track lexical bindings,
the consuming schema, and the refinement evidence alongside the inferred
type, optionality, shape, domain, order, and contextual requirements. Prove
that successful elaboration constructs a well-typed Core term, assigns a
unique checked meaning, and records the requirements its execution uses.

Start with ordinary functions and the table helpers that make Rupam distinctive.
Infer parameter roles from their uses, carry reduction and transform scope
separately for each parameter, and preserve latent requirements when a
function is passed as a value. Instantiate Hindley–Milner schemes with fresh
type, shape, row, and policy variables. Recheck deferred fields in each
consuming schema while retaining resolved lexical bindings. Prove that
common-type selection, optional lifting, and literal defaulting insert only
the coercions permitted by the spec. C41–C42, C59–C63, C100–C104, and C124
exercise the interactions. [Types](../spec/types.md)
· [Toohey et al.'s Lean development](https://github.com/mtoohey31/tabular-types)
· [OutsideIn(X)](https://simon.peytonjones.org/assets/pdfs/outsideinx.pdf)

The specification permits `Column<T>` on parameters, with whole vectors
outside a table and deferred column expressions in consuming stages.
Result signatures use it as display notation. The checked calculus models
internal roles. A parser theorem for the surface annotation is still open.
[Types](../spec/types.md#inference-core)

### Principality of the helper checker

For 1.0, require principal qualified schemes before defaulting for the
reusable helper core. The first proof covers rank-1 lexical schemes,
structural rows, shapes, presence, numeric constraints, and latent missing
policies. Across the language, require sound checking, coherent
elaboration, and extraction that preserves typing, inferred facts, and
observable behavior when it preserves scope and demand. Extend the
principality guarantee as the constraint rules for each fragment are proved.

For a fixed lexical environment `Γ`, inference should
return a derivable scheme `∀α. Q ⇒ τ`. For every competing derivation
`P | Γ ⊢ e : υ`, prove that a sort-preserving substitution `θ` fixes the
free variables of `Γ`, satisfies `υ = θτ` modulo the specified type
equations, and gives `P ⊨ θQ`. Local variables eliminated from `Q` may
require existential witnesses. In the presence of a lexical given, the
entailment is relative to that given. [HM(X)](https://onlinelibrary.wiley.com/doi/full/10.1002/%28SICI%291096-9942%28199901/03%295%3A1%3C35%3A%3AAID-TAPO4%3E3.0.CO%3B2-4)

A proof for this core is feasible if the compiler preserves the solutions
of its generated constraints. The current solver supplies a counterexample
to that premise. Unifying against a vector can commit to the direct
representation before a later constraint requires the scalar containing a
whole vector. A propagation fixpoint can also leave contradictory selected
presence constraints unresolved. `IndexedTypeProblem.solveTotal_principal`
already gives exact factorisation for finite indices and guarded ordinary
type equations. It provides an executable reference for the middle of the
proof. Start with the late scalar restriction as an end-to-end check of
the representation change. The existing counterexample exercises solver
operations directly. Find a resolved source term that emits that
constraint sequence, or prove that generation excludes it. Keep the
solver counterexample as a regression in either case.
[Compiler counterexamples](specification-map.md#counterexamples-in-the-compiler)

1. State the resolved source rules independently of the OCaml traversal.
   Generate constraints for abstraction, application, let, records,
   and the primitive signatures that appear in the helper core. Include
   presence subsumption, numeric promotion, scope emptiness, and the policy
   and order requirements that survive abstraction. Prove both directions
   by induction on source typing. Each derivation gives a solution of the
   generated constraints, and each solution gives a derivation with the
   same interface. Use fresh internal indices for each subterm and give
   nested helper calls the same lexical identities and latent obligations
   as their definitions.

2. Retain the two guarded equations for vector representation until the
   shape constraints decide between them. For each surviving branch,
   solve value-type equations and open rows. Extend the existing ordinary
   unifier proof to records with distinct labels, row tails, nominal
   constructors, and the numeric kind restriction. Each rewrite must
   preserve exactly the original solutions after substitution and projection
   of fresh variables. This includes the row-tail step that introduces a
   common fresh tail, and the scheme rewrite that retains residual branches.
   A contradiction needs evidence that every branch fails. Use the finite
   Lean solver as an oracle for small cases and compare production
   propagation against it. [Index and type solver](../../formal/Rupam/IndexConstraints.lean)

3. Generalise the normalized interface and its residual constraint as one
   qualified scheme. If branch `i` has guard `Gᵢ`, residual predicates
   `Rᵢ`, and interface `τᵢ`, keep a common interface `t` and the
   disjunction of `∃βᵢ. Gᵢ ∧ Rᵢ ∧ t = τᵢ`, where `βᵢ` are internal
   variables private to that branch. Prove that projection preserves the
   set of interfaces at each fixed lexical assignment by choosing the
   branch and its witnesses from each concrete solution. For the symbolic
   theorem, substitute the competing interface for `t`. Each valuation
   satisfying its assumptions must satisfy at least one residual branch,
   with the branch allowed to vary across valuations. Check that
   `Types.generalize_over` and instantiation copy
   every quantified index reachable through a residual rule and its type
   equations, while shared lexical variables keep their identities. The
   completeness induction uses fresh instantiation at references and
   applies the principal scheme of the definition in the let case.
   Together with the two preceding lemmas this gives the factorisation
   theorem. [Scheme instantiation](../../formal/Rupam/QualifiedSchemes.lean)

4. Connect the theorem to the production checker. Check that the
   constraints emitted by `Infer` and elaborated primitives implement the
   declarative generation rules. For solver rewrites, verify equivalence in
   both directions or verify a certificate that proves it, including
   branches removed by contradictions. A checker that validates only the
   chosen solution gives soundness of that solution. Principality also
   requires coverage of the discarded alternatives. Regression cases
   should exercise late scalar restriction, contradictory selections, and
   defaulting to a legal collection when the preferred collection fails.
   Test that differing generation orders give mutually entailing schemes.
   Defaulting and elaboration coherence have their own theorems. Where
   surviving elaborations could yield different observations, use the
   specification's priority rule or ambiguity diagnostic.

Extend the theorem to staged helpers after the grammar fixes how schema,
domain, and order witnesses enter each consuming context. For refinements,
prove that extracting `age >= 18` into `adult(age)` preserves the facts that
`filter` can infer in the specified abstract domain. Check generalisation
under local givens and prove that snapshot facts stay within the scope of
their evidence. Extension-defined constraints need their own preservation
and entailment arguments before they enter the theorem. Any broader
principality claim must account for local assumptions. [OutsideIn(X), §§4–5](https://simon.peytonjones.org/assets/pdfs/outsideinx.pdf)

## 2. Guarded evaluation and helper extraction

Give the checked `Guarded` construct one semantics for conditionals,
matches, fallback, and Boolean short-circuiting. Keep the observation domain,
enclosing group, and active mask explicit. Prove that nested guards intersect
their masks, an inactive operand produces no failure, and a demanded
reduction evaluates over the whole group. A refinement derived from a guard
applies only to the rows that passed it.

State extraction equivalence for a hygienic, well-typed helper whose
contextual arguments retain the same consumption sites. Compare successful
values, `None`, row identity, order, and failures. Ordinary arguments
evaluate eagerly, while deferred expressions are rechecked at the consuming
stage. Moving a guarded computation into an eager argument therefore needs
its own proof. Work through C110, C119, C123, and C124 before extending the
theorem to more syntax. [Operational semantics](semantics.md)
· [Cheney, Lindley and Wadler](https://www.research.ed.ac.uk/files/18383912/Cheney_Lindley_ET_AL_2013_A_practical_theory_of_language_integrated_query.pdf)

## 3. Refinements and locked evidence

Prove the inference rules for presence, exact integer bounds, floating-point
rounding, and reduction definedness. Index snapshot evidence by input
identity, stage, target assumptions, group, and active rows. Require an
explicit preservation theorem for transport across stages. Prove that
generalisation cannot capture snapshot facts and that removing a check
preserves all outcomes the locked environment permits. Use C114, C117, C120,
and C122 to exercise rejected evidence. [Refinements](refinements.md)
· [Locking](../spec/session.md#evidence-and-locking)

## 4. Table verbs and the standard library

Finish the relational Core with typed schemas, nominal keys, group
membership, and order witnesses. Prove row preservation for mutation,
cardinality and missing-key behavior for joins, and the schema and order
rules for projection, reshaping, and windows. Extend value semantics to
records, variants, patterns, dates, strings, vectors, and every standard
primitive. Check the boundary cases for numerical operations against their
portable contracts. [Tables](../spec/tables.md)
· [Standard library](../spec/stdlib.md)

## 5. Effects, boundaries, and preservation

Model contracts, ingestion, session revisions, and locked execution as
transitions over immutable inputs and structured outcomes. Prove failure
atomicity for committed session state and trace preservation for external
effects. State the Arrow, file-format, and native-library assumptions used
by each backend proof. Runtime performance claims need measurements under
the conditions specified by the project. [Contracts](../spec/contracts.md)
· [Session](../spec/session.md) · [Runtime](../spec/runtime.md)

Maintain a mapping from each normative rule to its Lean definition, theorem,
and conformance fixtures. The full language claim requires checked coverage
of that mapping. Differential tests compare the implementations on concrete
cases. Compiler preservation requires an additional proof or a sound
validator at each translation boundary covered by the claim.
[Conformance](../spec/conformance.md) · [Compiler preservation](metatheory.md#from-language-soundness-to-compiled-correctness)

## Self-defining statistical operations

The alpha.3 experiment depends on helper principality. A library definition
uses the same inference rules as a user helper. Once its Core primitives
have principal signatures, the helper theorem gives the definition a
principal scheme with its inferred presence, shape, and contextual
requirements. Compare the derived scheme with the existing builtin
contract at the same lexical environment. Prove mutual entailment for
the supported calls. Any deliberate difference in admitted calls or
requirements needs a specification decision. [Self-defining language brief](../briefs/self-defining-language.md)

Start with `center` from the standardizers, using the current checked
`mean` primitive. Compare the scheme and observations on a required
nonempty group, an optional input with each applicable missing policy,
and an empty vector or pooled summary. Also check a guarded call that
demands the reduction on only some rows. The result must follow the
original group, active rows, and policy capture rules. Use the same
helper through a higher-order call to check that library definitions
exercise the ordinary instantiation path.

Then test a derived `mean` against a candidate fold interface. Prove that
the fold can express the reduction's empty and all-missing results,
ordered or unordered traversal as specified, and policy-dependent
failure. A term can terminate with failure. A native rewrite also needs
a proof about the observable values and failures under the specified
floating-point and overflow rules. For example, a host sum that
overflows on an intermediate prefix cannot implement a rule that checks
only the exact final sum. Keep the structural lowering as the comparison
case for the experiment. [Operational semantics](semantics.md) · [Backend preservation](metatheory.md#from-language-soundness-to-compiled-correctness)

The semantic kernel can check that a derived definition has a valid Core
typing and that a native rewrite preserves its observations. The
principality theorem must account for all valid instances of the
definition. In alpha.4, the interface can generate the rules and Lean
definitions for the selected primitives. The derived library operations
can get their schemes and reference entries from their checked
definitions. That division depends on the pilot preserving the current
guarantees and meeting the brief's checking and lowering measurements.
[Language interface brief](../briefs/language-interface.md)

## Release dependencies

The alpha.1 proofs work over checked inputs. They cover equality-join
provenance and coalesced keys, fixed entry groups, filter and projection key
preservation, distinctness, portable integer bounds, reduction policies,
integer ranges, sequences and element lookup, and positional operations
over checked order witnesses.

Finite contract validation and evidence coverage also have standalone laws.
The month and year laws use the bundled Gregorian calendar. The vector
model proves slices once both inclusive positions have been checked.

| Milestone | Proof work that depends on it |
| --- | --- |
| Alpha.2 | Prove the [helper core principality theorem](#principality-of-the-helper-checker) and connect it to the compiler. Prove soundness for inferred refinements and latent predicates. |
| Alpha.3 | Prove elaboration into the agreed Typed Core, including guarded demand. Connect the join and order laws to checked schemas and ordering requirements, and extend the model to the transformation grammar. Specify the semantic kernel and check a [derived statistical operation](#self-defining-statistical-operations) against its existing contract. |
| Alpha.4 | Generate executable rule definitions from the language interface and connect them to the existing theorems. Extend those definitions and proofs alongside each new construct. |
| Alpha.5 through beta.3 | State session transitions and invariants with the alpha.5 abstract model. Connect the beta.1 implementation, prove snapshot evidence transport and invalidation once beta.2 defines the evidence lifecycle, and finish the session proofs in beta.3. |
| Before 1.0.0 | Prove the implementation respects the grammar, checker, Core and target semantics, or supply sound validators at translation boundaries. Establish the supported host and floating-point assumptions. |
