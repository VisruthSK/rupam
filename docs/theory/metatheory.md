# Metatheory

| Property | Statement | Status |
| --- | --- | --- |
| Type preservation | evaluation preserves types, shapes and domains | checked pointwise terms carry their result type and shape in Lean. General preservation remains a conjecture |
| Domain safety | incompatible observations cannot combine implicitly | proved for column alignment, equal-length vector alignment, and the separation of vectors and columns |
| Lifting | a lifted pointwise helper agrees with its scalar body at each aligned position and receives exact-type arguments whole | proved for checked calls and connected to inference for resolved, unannotated first-order helpers with integer arithmetic and Boolean guards. Grouped calls are modeled separately |
| Principality | every sound scheme is an instance of the inferred scheme under the same lexical environment | proved for generalised ordinary lambda typings and for residual schemes in the qualified fragment with unary pointwise and contextual application and let-bound values. A principal family is also proved for supplied finite index constraints with guarded ordinary type equations. Compiler correspondence remains open. [Proof roadmap](formalization.md#principality-of-the-helper-checker) |
| Context safety | requirements are discharged at consumption sites | proved for checked contextual terms and the annotated contextual source fragment. The first missing requirement determines rejection. Related environments and matching policy decisions preserve observations at the same scope |
| Source elaboration | accepted source has a checked elaboration and a coherent meaning | proved for the modeled scalar and column expressions and the ordinary lambda fragment |
| Deferred argument linking | resolving deferred columns at each consuming stage preserves execution | proved for finite checked pipelines in the contextual source fragment |
| Extraction equivalence | extracting an expression into a helper preserves meaning | proved for checked contextual calls with arguments that have no immediate requirements, including selective stage linking and failed discharge. General extraction remains open |
| Grouping stability | mutation cannot invalidate an established grouping witness | Lean retains the entry key reader and the same row-domain witness through column replacement. Whole-verb lowering remains open |
| Guard safety | inactive computations cannot fail | proved for the modeled branch-selection rules, guarded reduction and grouped coalescing. General safety remains a conjecture |
| Pattern matching | the first applicable arm sees its selected positions | proved for the modeled patterns, pointwise guards, and scoped arm bodies |
| Refinement soundness | inferred predicates hold for evaluated values | proved for selected checked integer arithmetic and row predicates passed to `Filter`. Checker inference remains open |
| Evidence locality | snapshot evidence cannot escape its scope | conjecture |
| Backend preservation | compiled programs preserve the specified observable semantics | evaluated by conformance and differential tests. General preservation remains a conjecture |

Extraction equivalence distinguishes Rupam from dataframe languages with
nonstandard evaluation: a reusable helper means what its inline body means.

## Lean development

The [Lean core](../../formal/Rupam/Core.lean) models required and optional
Bool and Int values, scalar broadcasting, aligned vector and column
arithmetic, and pointwise guards. A column's domain includes its identity
independently of its length. Integer operations return a portable integer or an
explicit failure. Integer summation is invariant under permutation and checks
the sum of absolute values. A guarded reduction receives the entire group and
broadcasts one result to the selected rows, or skips the reduction when the
selection is empty. [Grouped coalescing](../../formal/Rupam/Grouped.lean)
evaluates the left operand on active rows. One missing value demands the
fallback on the entire group. Successful evaluation preserves the active rows
and their order. [Policy resolution](../../formal/Rupam/Policy.lean) models
how a single decision point captures its lexical policy and how a consuming
site fills an unresolved requirement.

The [lifting module](../../formal/Rupam/Lifting.lean) translates a checked
scalar helper body to Core at a chosen shape. Its proof compares the lifted
body at one position with a direct scalar evaluation on the inputs at that
position. The equality includes missing results and arithmetic failures.
The [scope module](../../formal/Rupam/Scope.lean) fixes the vector or group
and puts the active positions in the result type. Branches evaluate on the
positions that select them. A demanded reduction or transform evaluates
its input over the entire collection, then broadcasts its scalar result or
returns the value at each selected position. The same rule applies if the
input contains another reduction.

The [application module](../../formal/Rupam/Application.lean) composes these
rules for demanded first-order calls over checked arguments. Arguments
evaluate in order, with the scope of each argument preserved. The helper
receives their values at each position. An argument can fail even when
the body ignores it. The checked higher-order calculus carries each
callee's latent requirements through application. The substitution proof
preserves those requirements and lexical bindings. [Pointwise source inference](../../formal/Rupam/PointwiseSource.lean)
infers parameter types from the resolved helper body and source arguments,
then proves that the resulting call preserves the source body evaluation at
each demanded position. Deferred columns recheck
their named fields against the consuming stage, while captured lexical
values retain their identity. Source argument evaluation and inference of
these roles and requirements remain outside the checked calculus.

[Elaboration](../../formal/Rupam/Elaboration.lean) proves coherence for the
modeled pointwise source expressions. [Ordinary inference](../../formal/Rupam/OrdinaryInference.lean)
checks generated type equations and returns a typed term that erases to the
resolved source. Its [operational semantics](../../formal/Rupam/OrdinarySemantics.lean)
proves that the typed term and resolved source produce the same observation.
Every checked ordinary typing supplies a solution to the generated
equations. The solver finds a most general unifier on success, succeeds
with sufficient fuel whenever a solution exists, and a rejection other than
fuel exhaustion implies unsatisfiability. This yields eventual acceptance
exactly for the sources with a checked ordinary typing.
`OrdinaryCore.inferred_typing_principal` specializes the inferred lexical
context and result together. `OrdinaryCore.generalised_scheme_principal`
gives scheme instantiation for alternative typings at the same inferred
lexical context. The ordinary source grammar covers literals, lexical
references, lambda abstraction and application.

The contextual [source semantics](../../formal/Rupam/SourceSemantics.lean)
interprets the source typing rules directly. [Selective linking](../../formal/Rupam/SelectiveLinking.lean)
checks the schemas required by each stage's statically used arguments. The
usage analysis includes both arms of a guard. The proof shows that unused
bindings cannot affect evaluation or require fields at that stage.
[Pipeline preservation](../../formal/Rupam/AnalyticalPipeline.lean) extends
the equality to finite checked pipelines whose later stages can depend on
earlier results. It preserves the active rows, values, missingness, and
failures of the modeled source calculus.

[Match selection](../../formal/Rupam/MatchSelection.lean) proves that a
successful arm suppresses all later tests.
[Match execution](../../formal/Rupam/MatchExecution.lean) proves that each
arm reads only its selected positions and an unselected arm cannot fail.
The [pattern rules](../../formal/Rupam/Patterns.lean) cover literal,
optional, and product patterns. The [integer range theorem](../../formal/Rupam/IntegerPatterns.lean)
equates overlap detection with the existence of a portable integer in both
ranges.

| Lean theorem | Spec rule |
| --- | --- |
| `Align.columns_same_domain` | Combining columns requires a common observation domain. [Types](../spec/types.md#shapes-and-lifting) |
| `Align.infer_complete`, `Align.infer_rejects_iff` | Pairwise alignment accepts exactly the shape combinations in the alignment judgment. It rejects recycling and implicit vector-to-column alignment. [Types](../spec/types.md#shapes-and-lifting) |
| `ScalarBody.lifting`, `ScalarBody.lower_nested_pointwise`, `ScalarBody.vector_lifting` | Pointwise helper bodies lift element-wise, including composition and nested pointwise guards. Vector collection preserves position order. [Types](../spec/types.md#shapes-and-lifting) |
| `ScopedCalculation.call_at`, `ScopedCalculation.call_argument_failure` | At a demanded call, checked argument computations precede evaluation of the body. [Syntax](../spec/syntax.md#grammar) |
| `ValuesAt.mem_select_iff`, `ScopedCalculation.branch_inactive`, `ScopedCalculation.reduce_broadcast`, `ScopedCalculation.transform_at` | Guards change the active positions. A demanded operation reads its full vector or group and aligns its output to the selected positions. [Types](../spec/types.md#shapes-and-lifting) |
| `sumInt_perm` | Integer summation is exact and overflows when the sum of magnitudes leaves the Int range, independent of order. [Standard library](../spec/stdlib.md#reductions) |
| `countRows_exact`, `sumInt_skip_present_iff`, `reduceBoolean_keep` | Counts are exact, sums are present precisely when a present value contributes and the sum of magnitudes fits, and a decisive Boolean value determines the result under `keep`. [Missing values](../spec/missing.md#results) |
| `addInt_bounds`, `addInt_no_overflow_of_bounds`, `addInt_translation_injective` | Sound operand intervals bound a checked sum. A translated integer key stays unique on successful evaluation. [Types](../spec/types.md#sign-interval-and-presence-refinements) · [Tables](../spec/tables.md#keys-and-joins) |
| `subtractInt_bounds`, `subtractInt_overflow_iff`, `multiplyInt_bounds`, `multiplyInt_no_overflow_of_bounds`, `absInt_positive_iff` | Checked subtraction and multiplication obey their interval bounds. Absolute value is portable and positive exactly for nonzero input. [Types](../spec/types.md#numbers) |
| `divInt_truncates`, `divInt_sign`, `modInt_sign`, `modInt_exact` | Integer division truncates toward zero. Integer modulo follows the divisor's sign, with zero when divisible. Both results are portable for a nonzero divisor. [Types](../spec/types.md#numbers) |
| `JoinKeys.run_succeeds_iff`, `JoinKeys.mem_rows_iff`, `JoinKeys.rows_nodup` | Equality joins check declared multiplicity and required coverage, never match missing keys, and emit each contributing observation pair or outer row once. [Tables](../spec/tables.md#keys-and-joins) |
| `JoinKeys.left_join_preserves_key`, `JoinKeys.right_join_preserves_key` | A preserved side's unique key remains unique when each of its rows matches at most one row from the other side. [Tables](../spec/tables.md#keys-and-joins) |
| `JoinKeys.full_join_preserves_required_coalesced_key`, `JoinKeys.coalesced_key_present`, `JoinKeys.runFilterLeft_succeeds_iff` | Required, unique keys from both sides give a required, unique coalesced key in a full join. Semi and anti joins apply the selected missing-key policy and select from the original left rows. [Tables](../spec/tables.md#keys-and-joins) |
| `OrderedScope.shift_at_source`, `OrderedScope.shift_at_boundary` | A positional shift reads the full enclosing collection in the supplied order and fills only out-of-bounds positions. [Standard library](../spec/stdlib.md#transforms) |
| `Group.arrange_permutation`, `Group.arrange_strict_of_unique`, `Group.sliceHead_at`, `optionalBefore_missing_last` | Arrange permutes row identities, a unique sort key establishes strict order, and head slicing keeps the prefix. Missing values sort last in either direction. [Tables](../spec/tables.md#order) |
| `Grouping.start_entry_key`, `Grouping.keys_nodup`, `Grouping.summarize_at`, `Grouping.broadcastSummary_at`, `Grouping.broadcastSummary_excluded` | A summary provides one value per observed entry key. Broadcasting that summary to the original row domain gives an absent group-dependent result on excluded rows. [Tables](../spec/tables.md#verbs) · [Missing values](../spec/missing.md) |
| `FilterResult.skip_retained_iff`, `FilterResult.keep_retained_iff` | Both policies retain rows with a true predicate, and only `keep` retains rows with an unknown predicate. [Missing values](../spec/missing.md) |
| `RowInclusion.preserves_key`, `ResolvedNames.project_preserves_key`, `distinctKeys_skip_iff`, `distinctKeys_keep_iff`, `distinctKeys_nodup` | Row restriction and projection of a retained key preserve uniqueness. Distinctness emits exactly the eligible keys, each once. [Tables](../spec/tables.md#keys-and-joins) |
| `integerRangeValues_agrees_with_pattern`, `integerSequence_mem_positive`, `integerSequence_mem_negative`, `indexPosition_out_of_bounds` | Finite range expressions agree with the integer pattern bounds. Sequences include exactly the reachable positions. Element lookup is one-based and detects out-of-bounds positions. [Syntax](../spec/syntax.md#ranges-and-indexing) · [Standard library](../spec/stdlib.md#vectors) |
| `sumBool_skip_exact`, `minInt_skip_bound`, `maxInt_skip_bound`, `reduceExtremum_error_iff` | Boolean summation counts true cells. Integer minimum and maximum choose present input values and bound all present inputs under `skip`. Missing inputs are rejected under `error`. [Standard library](../spec/stdlib.md#reductions) |
| `checkRequired_iff`, `checkUniquePresent_iff`, `checkPrimaryKey_iff`, `checkPresentAssertion_iff`, `checkRequiredForeignKey_sound` | Finite checks establish presence, uniqueness among present values, and the facts a required foreign key supplies for a join. An assertion that passes on a missing cell proves a fact only about present values. [Contracts](../spec/contracts.md#validation) |
| `checkObserved_iff`, `CheckEvidence.of_complete_observations` | An executable test certifies its inspected successes. Applying the certificate to all permitted outcomes requires a completeness premise. [Session](../spec/session.md#evidence-and-locking) |
| `selectorRange_at`, `Stage.remapColumns_preserves_key`, `JoinKeys.checkOutputNames_collision` | A selector range retains the schema sequence. Renaming a checked field preserves its key, and duplicate retained names invalidate a join schema. [Tables](../spec/tables.md) |
| `Grouping.summarize_without_groups`, `summarizeUngrouped` | Grouped evaluation over no observed groups produces no rows. Ungrouped evaluation invokes the summary on the whole input and returns one row on success. [Tables](../spec/tables.md#verbs) |
| `sliceAtPositions_length`, `sliceAtPositions_at`, `reduceVector_push`, `memberOfVector_unknown_iff` | A checked slice visits the requested positions in order. A vector fold evaluates from left to right. For a present membership operand, an absent candidate can make a miss unknown. [Syntax](../spec/syntax.md#ranges-and-indexing) · [Standard library](../spec/stdlib.md#vectors) |
| `addCalendarMonths_index`, `addCalendarMonths_day`, `addCalendarYears_index` | Calendar offsets move by the requested number of months, and clamp the day to the resulting month's length. [Types](../spec/types.md#dates-and-times) |
| `PolicyDemand.resolve_sound`, `DischargesPolicy.resolve`, `PolicyDemand.resolve_failure_iff` | A policy stays fixed once captured. An unresolved policy takes the first applicable source, and fails when none is available. [Missing values](../spec/missing.md#scope) |
| `Term.profile_inline`, `Term.extraction_preserves_decisions`, `Term.profile_pointwise_perm` | Nested helper calls and their inlined forms choose the same policies in the modeled fragment. Swapping pointwise operands permutes their requirements. [Types](../spec/types.md#contextual-requirements) |
| `Group.completeCoalesce_when_present`, `Group.completeCoalesce_when_missing`, `Group.coalesce_preserves_rows` | A grouped coalesce demands its fallback only where needed, with the full group available to a demanded reduction. Grouped mutation preserves alignment. [Types](../spec/types.md#shapes-and-lifting) · [Tables](../spec/tables.md#verbs) |
| `divide_by_nonzero`, `nonzero_ne_zero` | Dividing by `nonzero(d)` equals dividing under the guard `d != 0`, and never divides by zero. The library's `scale`, `standardize` and `rescale` rely on it. [Standard library](../spec/stdlib.md#transforms) |
| `reduceSkip_isSome`, `reduceSkip_present`, `reduceSkip_append`, `countPresent_pos` | For an associative combine function under `skip`, a reduction is missing exactly when no value is present, and it can be computed in parts. [Missing values](../spec/missing.md#results) |
| `Newtype.unwrap_wrap`, `Newtype.wrap_unwrap`, `Wrapped.equal_iff_values_equal`, `ScopedCalculation.unwrap_at`, `ScopedCalculation.unwrap_succeeds` | A newtype and its base value determine each other, so equality on base values is equality of newtypes. Unwrapping works element by element, keeps missing values and never fails. [Types](../spec/types.md#newtypes) |
| `Wrapped.unwrap_establishes` | Unwrapping gives back the refinement that wrapping established. [Types](../spec/types.md#newtypes) |
| `KeyType.join_newtypes_iff`, `KeyType.newtype_never_joins_base`, `KeyType.join_representation` | Keys of two newtypes join only when the newtype is the same. A newtype never joins its base type. [Tables](../spec/tables.md#keys-and-joins) |
| `Enum.order_by_position`, `Enum.name_injective` | Comparing two enum values is comparing the positions of their names in the declaration, and a name stands for one level. [Types](../spec/types.md#variants-and-enums) |
| `Enum.reorder_total`, `Enum.reorder_keeps_equality` | Reordering gives every level exactly one place in the new order, and two reordered values are equal exactly when the values were, so `==`, `in` and joins do not depend on the order. [Types](../spec/types.md#variants-and-enums) |
| `Enum.position_stored`, `Enum.store_injective` | A stored value gives back the level that it was written from. [Types](../spec/types.md#variants-and-enums) |
| `Expr.constant_sound` | Evaluating a constant while checking gives the value that checked execution gives, and an expression reported as certain to fail always fails. Vectors and columns are treated as unknown. [Types](../spec/types.md#constants) |

Not yet proved for constants: calls to functions, `match`, records, and the
primitives other than `Int` addition and Bool logic. The `constant-*` conformance
cases and the property tests cover them.

Not yet proved for enums: that the checker's order of a value is the order its
column has, and rejects every combination of two orders. The `enum-reorder*`
conformance cases check it on every target. Also not proved: that the generated `sort`, `max` and `min`, which work
on positions, agree with the reference evaluator, and that a call to a shared
helper agrees with its inlined body.

Trusted for enum columns: that an ordered factor in R and `pl.Enum` in Polars
order and compare values by the position of their level, which is what
`Enum.order_by_position` states. The `enum-column-*` conformance cases check it
on every target.

Trusted for reading and parsing enums: that `factor(levels, labels)` in R, and
`replace_strict` and a cast to `pl.Enum` in Polars, give each stored value the
level that declares it, which is what `Enum.position_stored` states. The
`enum-schema*` and `parse-enum*` conformance cases check it on every target.

Not yet proved for newtypes: that erasing them from typed Core preserves
evaluation of a whole program, that the interval analysis in `lib/fact.ml`
agrees with `Wrapped.refined`, and the exhaustiveness of patterns over a
refined newtype.

Run `lake build` in `formal/` to check the proofs. From the repository root,
`python formal/check.py` (Python 3.11+) runs the cases listed in
`formal/check.py` against the same TOML expectations used by the OCaml
reference runner.
The Lean cases translate the fixture inputs by hand. The check also compiles
the overflow example for `int-sum-overflow-any-order`.

The Lean workflow runs on changes under `formal/` or to the workflow file.
The local and CI checks use the pinned toolchain, treat warnings as errors,
and reject dependencies on axioms outside Lean's standard foundational axioms.

The checked fragments use Lean's kernel and bundled libraries. The axiom
audit allows `propext`, `Quot.sound` and `Classical.choice`. Executable fixture
comparisons also rely on Lean's evaluator, Python's TOML reader and the manual
translation of fixture inputs. The join model assumes checked, same-type key
readers, with any missing composite component represented by an absent
whole key. The shift model takes an already established order. The finite
Float means in the fixture adapter cover the chosen inputs and do not
establish a portable binary64 semantics.
The date model uses Lean's bundled `Std.Time` proleptic Gregorian day and
month definitions. Day movement in the fixtures uses its epoch-day arithmetic.

## From language soundness to compiled correctness

Prove language properties about the specified semantics. Use shared
fixtures to check that the executable Lean fragment and the OCaml reference
agree, and use differential tests to compare generated R and Python with
the reference on the tested inputs. A claim for every emitted program also
needs a preservation proof for the compiler stages or a sound validator that
accepts each translation under the same input and runtime assumptions.
A property of every allowed source behavior then transfers to the emitted
program if every target behavior corresponds to an allowed source behavior.
[CompCert's preservation theorem](https://compcert.org/man/manual001.html)

The first validation boundary is checked TransformIR before and after a
logical rewrite. The optimiser can supply a certificate, and a small
independent checker can verify its premises and the exact input and output
subtrees. A failed check leaves the original Core in place. A guard rewrite
must preserve which rows can fail and which rows feed a reduction. Alive2
checks refinement between two LLVM IR fragments and bounds loop reasoning
by unrolling. Its approach motivates validating individual rewrites. A
bounded search alone leaves larger groups or tables outside the guarantee.
[Optimiser validation](../spec/future.md#optimiser-validation) · [Alive2, PLDI 2021](https://users.cs.utah.edu/~regehr/alive2-pldi21.pdf)

Backend certification would also need semantics for the supported host
operations and a verified link from the checked host AST to the emitted
program. Runtime versions, Arrow interchange, and the behavior of native
libraries are assumptions until covered by proofs. The relation should
preserve order, missingness, errors and effect traces, and allow only the
floating-point differences the spec permits. The tolerance used in
conformance comparisons alone cannot justify a rewrite that changes a branch
or a discharged obligation. [Dialects](../spec/dialects.md#effects-and-portability)
