# A machine-readable interface for the whole language

**Status:** Not started; the content of `0.0.0-alpha.4`.

## Objective

Every construct of Rupam has a typed interface declared in one place, an
`.mli` for the language itself. That covers expression forms, verbs,
builtins, missing policies, requirements, diagnostics and their typing
rules. The checker, the docs, the editor support and the Lean formalization
all derive from it. A rule changed in the interface changes everywhere, and a
proof refers to the same definition the checker uses.

Read first: [language core](language-core.md) (the verb table this extends),
`docs/theory/inference.md`, `docs/theory/formalization.md`, `formal/`.

## Design

- Extend the alpha.2 verb and builtin table to every construct. Each entry
  declares:
  - its syntax;
  - its typing rule, as data: premises over types, shapes, presence and
    requirements;
  - its evaluation rule for the reference evaluator;
  - its lowering;
  - its documentation;
  - its conformance cases.
- **Generated outputs:**
  - the spec's syntax and stdlib tables;
  - completion and hover;
  - the diagnostic catalogue;
  - a Lean file of definitions (`formal/Rupam/Generated.lean`) that the
    proofs import, so the formalization tracks the checker rather than a
    hand-copied model.
- **Checked against the checker:** a property test (QCheck) generates terms
  from the declared rules and requires the checker to agree with them, so the
  table cannot drift from the implementation.

## Is it worth it

Yes, if three things hold:
- the table stays data, not a second checker;
- the generated Lean replaces hand-written models rather than adding to them;
- each construct is added once.

The cost is front-loaded and the proofs benefit most: the metatheory today
models fragments by hand, and a generated definition makes every theorem
statement point at the implemented rule. If many constructs need an escape
hatch, stop and report it to the author, with the constructs and why they
resist a uniform declaration: that points at the language design, which the
author will revise if needed.

## Done

- Every construct in `docs/spec/syntax.md`, `tables.md` and `stdlib.md` has
  an interface entry.
- The spec tables, docs and completion are generated from the entries.
- The Lean development imports the generated definitions.
- The agreement property test runs in `scripts/dev check`.
