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
  checker (`standardize` in `lib/builtins.ml`). They are the first candidates
  to become Rupam definitions, deferred from pull request 12 to this
  experiment.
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

## Lessons from pull request 12

Pull request 12 split the checker into modules and declared each verb
once. The code is easier to follow, but not smaller. `lib/` grew from
13,590 lines at the start of that work to 14,076. New modules and their
interfaces cost lines. Moving code between modules saves nothing; only
removing per-operation special cases makes the compiler smaller.

Today each builtin is written out in up to eight places, roughly 200 match
arms in all (counted by constructor name):

| Place | What it holds per operation | Arms |
|---|---|---|
| `lib/prelude.ml` | name, flags such as `missing_is_value` and `positional` | 38 |
| `lib/builtins.ml` | signature and checker rule; special cases for `round` with digits, `floor_date` units, `pmin`/`pmax`, and the lambdas of `map`, `keep` and `fold` | 28 |
| `lib/dialect.ml` | how each reduction treats missing values | 3 |
| `lib/dplyr.ml`, `lib/polars.ml` | one lowering per operation and dialect | 28 + 28 |
| `lib/r_host.ml`, `lib/python_host.ml` | scalar lowering per host | 20 + 24 |
| `reference/reference.ml` | evaluation | 38 |
| `lib/runtime/*` | R and Python helpers some lowerings call | |

To cut this down, in order of payoff:

1. **One fold primitive for reductions.** Replace `Reduce of
   Prelude.reduction` with a fold that has an identity, a combine function
   and a presence rule. Then the reduction arms in every backend,
   `Dialect.reduction` and the presence rules in `Builtins.reduction` all
   disappear. Missing policy is already an implicit requirement
   (`Requirement`), so a definition in Rupam gets it without new machinery.
2. **Native lowering as data.** Where a definition matches a host
   operation (`mean`, `sd`, `stats::cor`, `pl.corr`), recognise its
   normalised form once and look up the host name in a table. Do not keep one
   match arm per operation per backend. The backends then only print.
3. **Row builtins as definitions or typed externs.** Most of
   `Builtins.signature` is arithmetic, string and date functions with fixed
   types. Write each one once in Rupam: as a definition where Core suffices,
   otherwise as a typed external declaration whose per-host name is data.
   Then the special cases in `Builtins.apply` go too.
4. **The standardizers first.** Deleting `Builtins.standardize` (about 50
   lines) is the cheapest pilot for the whole approach.
5. **Derived verbs after typed table functions.** `count` is
   `summarize(n = n(), by = ...)`; `distinct` and `slice_head` are similar
   compositions. Once table functions are typed (C137, which replaces
   `Template`), define such verbs in Rupam. Their arms in `Verbs`, `Dplyr` and
   `Polars` then disappear, and `Template` with them.

Report the result as lines removed from `lib/builtins.ml`, `lib/dialect.ml`,
the four backend files, `lib/prelude.ml` and `reference/reference.ml`,
against the lines of Rupam definitions added.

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
