# One definition per rule in the language core

**Status:** Steps 1 to 3 are done in pull request 12 and step 5 in
[pull request 44](https://github.com/VisruthSK/rupam/pull/44); step 4 is not started. The end of `0.0.0-alpha.2`, before the alpha.3 grammar, so each new
verb is written once. Breaking changes are welcome: alpha has no
compatibility promise and every format stays at version 1.

## Objective

Each verb, builtin, diagnostic and conformance case is declared in exactly
one place, and everything else derives from it: checker rules, lowering,
completion, hover, the spec's tables and the docs. The checker is split into
modules small enough to read, each with an `.mli`. Then the whole workspace is
reread and simplified.

Read first: `AGENTS.md`, [smaller checker](smaller-checker.md),
[transformation grammar](transformation-grammar.md), `docs/spec/development.md`.

## 1. Split `elaborate.ml`

It is one large module, so most checker edits recompile everything after it
and no part can be read alone. Split it along the smaller checker's lines,
each part with an `.mli` that exposes its abstract types and no mutable state:

| Module | Contents |
|---|---|
| `Solve` | the index solver: shapes, presence, requirements |
| `Infer` | expressions, helpers, schemes, generalisation |
| `Verbs` | table verbs, built from the verb table (step 2) |
| `Lower` | solved Core to TransformIR: lifting, guards, `Each` |
| `Elaborate` | the entry point: items, environment, the `item` and `program` API |

Each split keeps every test's output unchanged. Measure rebuild time after a
one-line edit in each module, before and after.

**Done.** The checker is these modules, each behind an `.mli`:

| Module | Contents |
|---|---|
| `Solve` | the index solver for shapes and presence |
| `Types` | value types over `Solve`: unification, generalisation, display |
| `Infer` | expressions and calls |
| `Requirement` | the requirement ledger: raise, reraise through a helper, decide, discharge |
| `Builtins` | each builtin's signature and checker rule, reductions and coalesce |
| `Template` | table functions: detection, definition and hygienic expansion |
| `Pattern` | match patterns and the names they bind |
| `Source` | file and contract schemas |
| `Helper` | instantiating a helper's body, and how it lifts |
| `Lower` | solved Core to the Core the dialects read, and shared helpers |
| `Elaborate` | declarations, helper definitions, `item` and `program` |

`Verbs` keeps the table verbs. Rebuild times are not yet measured.

## 2. A table for verbs and builtins

Today a verb is spread across `lib/verbs.ml`, `lib/dplyr.ml`, `lib/polars.ml`,
completion text, hover text, `docs/spec/tables.md` and the conformance cases.
Declare each verb and builtin once, as an OCaml value in one module:

- name, arguments with roles (column, key, selector, value, option), and
  result;
- requirements: missing policy, group scope, order;
- its checker rule, as a function from argument types to a result type;
- its lowering to the shared lowered form (step 3);
- its one-line description and the conformance cases that pin it.

Completion, hover, `:help`, the spec's verb table and the stdlib tables are
generated from it, and an expect test fails when the generated docs and the
committed spec differ. The `Prelude` table already does part of this for
builtins; extend it to verbs.

**Done, with one decision.** `Verb` declares each verb once as a closed
variant with its name, usage and options; the checker dispatches on the
variant, and completion, hover and `:help` read the declarations. Builtins
stay in `Prelude`, with signatures derived from their checker rules. The
spec's tables stay handwritten, because they are the author's prose and list
verbs not yet built: `test/unit/spec_test.ml` fails when a built verb or
builtin is missing from `docs/spec/tables.md` or `docs/spec/stdlib.md`.
Each declaration also lists its conformance cases; the conformance runner
fails when a verb lists none, or lists a case that is missing, not active on
every target, or never calls the verb. Each declared option carries its
kind (policy, columns, join key, relationship, count, column name), and
`Verbs` reads every option through one typed reader against the
declaration, so an undeclared or repeated option fails the same way on every
verb and completion offers exactly what the checker accepts. Requirements
are not yet part of the declarations.

## 3. Lowering shared below the dialects

dplyr and Polars each implement missing-value guards, lifting, checked
arithmetic, grouped reductions and the policy forms themselves. Add one
lowered form between TransformIR and the host syntax trees, with those
decisions made once:
- guards;
- the shape of each reduction;
- whether a check is emitted;
- the order of evaluation.

Each dialect then maps that form to its syntax. This is the `HOST` and
`DIALECT` split from the roadmap's after-0.1.0 list, brought forward because
the DuckDB SQL target in 0.1.0 needs it. The many-group dplyr slowdown is
fixed here once, not per dialect.

**Done as shared decisions, not a new IR.** With two dialects, a separate
lowered IR would repeat Core's constructors and add code. `Dialect` instead
makes the decisions both dialects shared, over TransformIR:
- each reduction's missing-policy form: require present values, drop missing
  inputs, or give a missing result when any input is missing;
- removing `assert_key` and the join coverage check from unchecked output;
- inlining `Lift` bindings.

Guards are already Core (`Guarded`, placed by `Lower`). Revisit a separate
lowered IR with the DuckDB SQL target, when a third dialect would share it.
The generated code did not change.

## 4. Conformance cases written once

Cases live in `docs/spec/conformance.md` and again in `test/conformance/*.toml`,
and the TOML files carry no title. Make the TOML files authoritative: each gets
a title and a spec section, and the spec's table is generated from them. CI
fails when they differ.

## 5. Reread and simplify before alpha.3

Read the whole workspace once, module by module, and delete or simplify:
- duplicated rules and dead entry points;
- defensive code the types already rule out;
- hand-written infrastructure a maintained dependency already provides;
- stringly typed paths left over from earlier designs;
- tests that duplicate a stronger property test.

Every module gets an `.mli`, so the public surface is deliberate. Keep each
`.mli` small, with abstract types where a representation should stay hidden.

Report:
- lines and modules before and after;
- every behaviour change, each as a conformance case or a spec edit;
- the build and test time.

## Done

- `elaborate.ml` is split, with every module behind an `.mli`.
- Verbs and builtins come from one table, and their docs and completion are
  generated from it.
- dplyr and Polars lower from one shared form.
- Conformance cases have one source.
- The reread is done, and its report is in the pull request.
- `scripts/dev all` and CI are green, with no unintended output changed.
