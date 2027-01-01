# Metatheory

| Property | Statement | Status |
| --- | --- | --- |
| Type preservation | evaluation preserves types, shapes and domains | checked pointwise terms carry their result type and shape in Lean. General preservation remains a conjecture |
| Domain safety | incompatible observations cannot combine implicitly | proved for column alignment, equal-length vector alignment, and the separation of vectors and columns |
| Lifting | a lifted pointwise helper agrees with its scalar body at each aligned position | proved for the checked Bool and Int fragment. Whole-vector and grouped evaluation scope are modeled separately |
| Context safety | requirements are discharged at consumption sites | proved for checked contextual terms with explicit scope and policy requirements. Policy requirements inferred through helper schemes are proved to give the same decisions as inline reductions |
| Principal types | every well-typed helper has a most general scheme | sketched for types, shapes, presence, scope emptiness and policy implicits in [Inference](inference.md); order independence is proved for presence and policy requirements and property-tested for the checker. Refinements and table stages remain open |
| Extraction equivalence | extracting an expression into a helper preserves meaning | proved for inlining arguments with no immediate requirements in checked contextual terms, and for the policy decisions of helpers of helpers. Property-tested for the checker and both targets. General extraction remains open |
| Grouping stability | mutation cannot invalidate an established grouping witness | conjecture |
| Guard safety | inactive computations cannot fail | proved for the modeled branch-selection rules, guarded reduction and grouped coalescing. General safety remains a conjecture |
| Refinement soundness | inferred predicates hold for evaluated values | conjecture |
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
the exact final sum. A guarded reduction receives the entire group and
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
preserves those requirements and lexical bindings. Deferred columns recheck
their named fields against the consuming stage, while captured lexical
values retain their identity. Source argument evaluation and inference of
these roles and requirements remain outside the checked calculus.

| Lean theorem | Spec rule |
| --- | --- |
| `Align.columns_same_domain` | Combining columns requires a common observation domain. [Types](../spec/types.md#shapes-and-lifting) |
| `Align.infer_complete`, `Align.infer_rejects_iff` | Pairwise alignment accepts exactly the shape combinations in the alignment judgment. It rejects recycling and implicit vector-to-column alignment. [Types](../spec/types.md#shapes-and-lifting) |
| `Sized.measure_sound`, `Sized.each_proved`, `Sized.each_refuted` | The length that the checker finds is the length that evaluation gives, for names, literals, ranges, `map`, a choice and a loop over two vectors. Vectors whose lengths are proved equal never fail to line up, and lengths known to differ always do. Slices, `match` and calls are not modelled. [Types](../spec/types.md#shapes-and-lifting) |
| `Compares.infer_complete`, `Compares.infer_sound`, `Compares.result_unique` | `==` compares two vectors as wholes, whatever their lengths, and otherwise aligns its sides. The shapes of its sides decide the shape of its result. [Types](../spec/types.md#shapes-and-lifting) |
| `Compares.vector_result_forces_single`, `Compares.single_result_forces_vector` | Beside a vector, the result's shape decides the other side's, so narrowing the shapes of an undecided comparison loses no valid program. [Types](../spec/types.md#shapes-and-lifting) |
| `ScalarBody.lifting`, `ScalarBody.lower_nested_pointwise`, `ScalarBody.vector_lifting` | Pointwise helper bodies lift element-wise, including composition and nested pointwise guards. Vector collection preserves position order. [Types](../spec/types.md#shapes-and-lifting) |
| `ScopedCalculation.call_at`, `ScopedCalculation.call_argument_failure` | At a demanded call, checked argument computations precede evaluation of the body. [Syntax](../spec/syntax.md#grammar) |
| `ValuesAt.mem_select_iff`, `ScopedCalculation.branch_inactive`, `ScopedCalculation.reduce_broadcast`, `ScopedCalculation.transform_at` | Guards change the active positions. A demanded operation reads its full vector or group and aligns its output to the selected positions. [Types](../spec/types.md#shapes-and-lifting) |
| `sumInt_perm` | Integer summation is exact and overflows when the sum of magnitudes leaves the Int range, independent of order. [Standard library](../spec/stdlib.md#reductions) |
| `PolicyDemand.resolve_sound`, `DischargesPolicy.resolve`, `PolicyDemand.resolve_failure_iff` | A policy stays fixed once captured. An unresolved policy takes the first applicable source, and fails when none is available. [Missing values](../spec/missing.md#scope) |
| `Term.profile_inline`, `Term.extraction_preserves_decisions`, `Term.profile_pointwise_perm` | A helper's latent policy requirements, instantiated at a call and supplied by the call site, give the same decisions as its body written inline, including through nested helpers. Swapping operands permutes the requirements. [Types](../spec/types.md#contextual-requirements) |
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
`python formal/check.py` (Python 3.11+) also runs the Lean versions of
`kleene-logic`, `sums-empty-and-missing-vectors`,
`reduction-inside-conditional` and `reduction-inside-coalesce` against the same
TOML expectations used by the OCaml reference runner. The Lean cases translate
the fixture inputs by hand. The check also compiles Lean examples for the
pending `inactive-branch-overflow` and `int-sum-overflow-any-order` cases.
These examples leave their Rupam conformance status pending.

The Lean workflow runs on changes under `formal/` or to the workflow file.
The local and CI checks use the pinned toolchain, treat warnings as errors,
and reject dependencies on axioms outside Lean's standard foundational axioms.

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
