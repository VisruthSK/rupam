# Architecture

One pipeline serves the REPL, the compiler and the reference evaluator:

```text
source ─ Frontend ─▶ Syntax ─ Infer ─▶ Draft ─ Lower ─▶ Core items ─┬─ Reference ─▶ values
                                ▲                                   ├─ R host + dplyr ─▶ R
                          Elaborate.env                             └─ Python host + Polars ─▶ Python
```

## Types

`Types.t` is the solver's type language. Scalars, vectors, options, tuples,
records, tables, variants and functions are Hindley–Milner types with
unification variables. Records and tables share one row representation; a row
is a set of named fields with an optional row variable, so column order is not
part of a type. Numeric literals carry a `number` constraint and default to
Int when unconstrained.

## Core

`Core` is the language of expressions: functions, values, conditionals, missing
values and reductions. It knows nothing about tables. An expression can hold a
term of a grammar, and `Core.Traversal` walks through that term once the grammar
says how to visit the expressions inside it.

`TransformIR` is the grammar of tables and verbs. It holds expressions without
knowing what they are. `Grammar` ties the two together: its `grammar` type lists
every grammar a program can use, so adding one is a compile error wherever it is
not yet handled.

The tree has two forms, told apart by the type each expression carries:

- `Draft` is the checker's private form, with `Types.t`. Its types can still hold
  unknowns, its missing policies can be pending, and a call to a generic helper
  carries the instance it opened.
- `Program` is Core proper, with `Ground.t`. Its types are solved, so it has no
  unification variables: what stays generic in a definition is a named
  parameter. Only Core has `Lift`, `Each` and shared `Call` nodes.

`Lower` is the only way from one to the other. Traversals work on both, and the
constructors that belong to one form cannot be written in the other.

An expression is built only by the functions of `Core.Traversal`: `draft`,
`solved`, and `remake` and `retype`, which rebuild one from another. A solved
node is checked when it is built or rebuilt. Its operands, branches and result
must have types that fit, and its column operands must belong to the same rows.
A node that breaks a rule is an internal error, not a diagnostic about the
program. A draft is not checked, because its types can still be unknown.

`Signature` declares the types of built-in functions and reductions. The checker
and Core both read it.

One node can't show whether a name is bound, or whether a column exists in its
stage. `Program.violation` checks these over a whole program. The conformance
and property tests run it, and `rupam` doesn't.

A grammar gives Core four things:

- the expressions its terms contain (`exists` and `map`)
- the rules its terms must meet at their type (`violation`)
- what a term does to rows: keep, choose, reorder, collapse, combine or generate
  them (`rows`)
- what a term reads from outside the program (`effects`)

A column's type names the rows it belongs to. Lowering gives the columns of a
table new rows after each stage that does not keep them.

Each expression carries its type, its shape (a scalar or a column of a row
domain) and its source span.
Every decision the checker makes is explicit in the tree: integer-to-float
conversion is a `Convert` node, optional lifting is a `Lift` node, missing
policies sit on reductions and filters, user functions applied to columns are
inlined, and names are resolved to binding identities. Back ends never consult
the checker.

`Core.operands` is the one rule for active rows. It pairs each operand with the
rows that demand it: the same rows as the expression, the rows an earlier operand
selects (`if`, `coalesce`, `and`, `or` and lifting), the rows that reach a match
arm, or the whole group (reductions and windows). `Checks` reads it to test an
operation only where it runs, and `Reference` to evaluate only the selected
operand.

A table is a source followed by stages. A source is a file, a contracted table,
a join, or an earlier table binding. Column expressions inside stages refer to
columns by name. Each table carries its ordered schema, keys and order.

A program is a list of items: definitions, type declarations, values to show
and tables to write. A table definition is an ordinary definition, so a
target program and a REPL session both bind each table once and refer to it
by name.

## Elaborate

`Elaborate.item env declaration` checks one top-level declaration and returns
the extended environment and its core items. Scalar inference, table verbs,
shapes, optionality, refinements and missing policies are one judgment. The
REPL, `rupam check`, `rupam compile`, the language server and the conformance
runner all call it.

The judgment is split by stage:

- `Infer` elaborates expressions to a draft. It calls `Verbs` for table verbs,
  `Builtins` for builtins, `Pattern` for match patterns, `Source` for files
  and contracts, and `Template` to expand table functions.
- `Requirement` keeps the ledger of requirements an elaboration raises
  (missing policy, order, group scope), reraises them through helpers, and
  decides and discharges them when the item closes.
- `Solve` holds the shape and presence indices under `Types`.
- `Helper` instantiates helpers. Their bodies stay drafts, so each use gets its
  own Core.
- `Lower` turns a solved draft into Core.
- `Elaborate` handles declarations and helper definitions. It also checks
  `lib/library.rp`, the standard-library functions written in Rupam, once per
  process. A call to one is an ordinary helper call.

`Verb` declares each table verb once, with its options and their kinds, and
`Prelude` each builtin.

## Back ends

A host lowers scalar core to its language and owns printing, worker startup and
source maps. A dialect lowers table core to its library. `Dialect` makes the
decisions every dialect shares (missing-policy forms, check erasure), and `Dplyr` and `Polars` render them. `R_host` with `Dplyr` and
`Python_host` with `Polars` each turn items into a script. The REPL sends
the same statements to a persistent worker, so each binding is evaluated once
and later items refer to it by name.
