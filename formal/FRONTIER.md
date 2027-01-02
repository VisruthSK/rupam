# Formalization frontier

Work on `formalization` in `.worktrees/formalization`. The author wants the
algebra first. Compiler correspondence is explicitly set aside. Check the
whole development with `python formal/check.py` from the worktree root.

## Qualified helpers

`QualifiedSource.let_inline_iff` in `Rupam/QualifiedInference.lean` handles
capture-avoiding substitution under arbitrary nested lambdas and lets. Keep
the definition's typing witness even for a dead binding. Otherwise inlining
can erase an ill-typed definition. `QualifiedSource.let_inline_principal`
in `QualifiedSchemes.lean` retains this witness. With a typable definition
at every lexical valuation, `inline_mutual_instances` proves mutual
instantiation of the two residual schemes.

## Open rows

`RowEquation.principal` in `Unification.lean` and
`IndexedRowEquation.principal` in `IndexConstraints.lean` cover arbitrary
finite systems of flat row equations with shared tails, ordinary field
equations and index guards. Unmentioned fields must satisfy `Outside`.
An empty extension witnesses feasibility but loses generality if fixed.
The field-slot encoding separates the absence tag from present values
and reserves disjoint variables for the ordinary solver. `checkRows` in
`Fixtures.lean` exercises conflicts, duplicate labels and projection.
Nested record constructors and source generation still need a connection.

## Execution

`QualifiedType.contextual` returns an `Outcome`, as the author approved, so a
call can fail before a scoped consumer requests a row.
`QualifiedType.observeCall` skips the call when the demand is empty.
`ContextTerm.evalQualified` evaluates contextual terms with these arrows, and
`evalQualified_preserves` relates it to the pure evaluation. The relation
`ContextType.RepresentsQualified` covers higher-order inputs whose closures
succeed on represented arguments. Eager failures inside a scoped operand
become failures at its demanded rows.

## Scope

The qualified, contextual and indexed source models have different
grammars. Residual principality retains existential constraints. The finite
index solver covers supplied guarded equations. Neither establishes the
full rank-1 helper result with open rows, numeric promotion and inferred
consumption roles. See `docs/theory/formalization.md` for the target.
