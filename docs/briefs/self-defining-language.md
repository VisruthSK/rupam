# A self-defining statistical language (experiment)

**Status:** High priority: step 10 of `0.0.0-alpha.3`, after the smaller
checker and alongside the Typed Core and kernel work, before the alpha.4
interface. If any part does not work (primitives that do not suffice, facts
a definition loses, native lowering that cannot be justified), stop and talk
to the author about how to make it work; do not fall back to special cases.

## Idea

Define statistical operations in Rupam itself, on a small, formally verified
set of Core primitives, instead of giving each operation its own typing,
evaluation and lowering declaration. Examples:
- `mean`, `standardize` and correlation;
- grouped transformations;
- eventually much of the graphics and modelling grammars.

The compiler then understands their definitions, with no special knowledge of
each function.

## Where it stands

- Core names each reduction in a closed variant
  (`Reduce of Prelude.reduction * policy * expr` in `lib/transformIR.ml`).
  Each one's missing-value behaviour is a per-reduction table
  (`Prelude.missing_is_value`), and every backend lowers each one by hand.
  A primitive fold with an identity and a combine function would replace the
  variant. `first` and `last` need order, which alpha.3 makes a requirement.
- `center`, `scale`, `standardize` and `rescale` are a desugaring in the
  checker (`standardize` in `lib/infer.ml`). They are the first candidates to
  become Rupam definitions, deferred from pull request 12 to this experiment.
- [Future](../spec/future.md) defers recursion as host functions without
  vectorisation, so a total, vectorised Core matches the current design. A
  recursive helper would lower to a host function, outside the total fragment.

## Consequences

- A new statistical operation needs no compiler change; extensions in 0.4.0
  become ordinary Rupam.
- Inference, refinements and requirements follow compositionally from the
  definitions, through principal types and refinement-carrying predicates.
- Verification reuses theorems about the Core primitives; the semantic kernel
  checks definitions, not a list of special cases.
- The standard library becomes a demanding test of the language's own
  expressiveness.

## Compilation derived from semantics

A restricted form of the Futamura projections: native code arises by
specialising the semantics rather than through a separate translation per
function. A definition such as correlation lowers to a native host operation
(`stats::cor`, `pl.corr`) only when a verified rewrite establishes their
equivalence under Rupam's numerical semantics, including missing values and
empty groups. Otherwise it lowers structurally. This replaces keeping a
reference implementation and one implementation per backend for each
function.

## A total Core

The portable Core could be total by construction: every accepted pure
computation terminates on finite, valid inputs. Iteration, reductions and
structural recursion stay available, and unrestricted recursion stays outside
the guaranteed fragment, as the spec already defers it. Totality strengthens
speculative evaluation (live previews), optimisation, verification and
reasoning about computations, without restricting ordinary data
transformation.

## Questions to answer first

1. Which primitives suffice? Likely candidates: pointwise maps, folds over a
   domain with an identity, grouping as a domain partition, ordering, and
   joins. Check that `mean`, `var`, quantiles, `lag`, `pivot_wider` and a
   correlation are all definable with them.
2. Can a definition keep the facts the checker currently gets from a
   dedicated rule? For example, `mean` of a present column is present when
   rows exist (pull request 9). If not, the refinement domain needs
   strengthening, not an escape hatch.
3. Does recognising a definition as a native operation stay tractable?
   Match on canonical forms produced by normalisation, never on source text.
4. What does it cost? Checking time per definition, and the generated code's
   readability and speed against the hand-written lowerings, measured with
   `foil`.

## Done (for the experiment)

The main open question is whether inference stays precise automatically at
interactive latency. Test that first, before committing to the architecture.

- **Semantic derivation:** library operations have no handwritten typing
  rules; their types, facts and requirements are derived from their
  definitions.
- **Precision:** derived inference keeps every guarantee the current checker
  gives, shown by expect tests on 10 standard-library operations.
- **Extensibility:** a new operation and its verified properties can be added
  without modifying the compiler.
- **Performance:** inferred summaries of definitions are cached against their
  exact dependencies, so interactive checking never re-analyses a whole
  definition, measured against today's checking latency.
- **Native lowering:** each operation lowers to the native call on both
  targets through a rewrite with an equivalence argument within the declared
  numerical limits, and passes the conformance and differential suites.
- **Compiler code removed:** report how many lines of compiler code
  disappear, not only how many library functions move into Rupam. Success
  means the compiler becomes a small, verified engine for interpreting
  statistical definitions, with the statistical knowledge in the library.
- A short report recommends adopting, adapting or dropping each of the three
  ideas.
