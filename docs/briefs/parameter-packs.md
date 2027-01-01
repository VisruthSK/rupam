# Inferred variadic parameter packs

## Objective

Generalize the variadic parameters proposed in [PR #138](https://github.com/VisruthSK/rupam/pull/138) to support statically typed argument forwarding, inferred signatures and automatic documentation inheritance.

## Syntax

Use `...name` to declare and expand a parameter pack. Reserve `..` for ranges and existing row syntax.

```rupam
fit_model(data, ...args) :=
  fit(data, ...args)
```

The checker infers the accepted arguments of `args` from its use in `fit`. Explicit type annotations are optional.

Support multiple independently inferred packs:

```rupam
analyze(data, ...fit_args, ...plot_args) := {
  model := fit(data, ...fit_args)
  plot(model, ...plot_args)
}
```

## Argument resolution

Unqualified named arguments resolve to the unique parameter that accepts them. Ambiguous names require pack qualification:

```rupam
analyze(data,
  intercept = TRUE,
  fit_args.method = "robust",
  plot_args.method = "smooth"
)
```

Unnamed extra arguments go to the one vector pack. A second vector pack is given whole, by name.

Arguments supplied by a wrapper are removed from its forwarded signature:

```rupam
fit_no_intercept(data, ...args) :=
  fit(data, intercept = FALSE, ...args)
```

Passing `intercept` to `fit_no_intercept` is a static error.

A pack forwarded to multiple functions must satisfy the requirements of every receiving function. Omitted arguments retain each receiver's defaults.

## Type system

Extend function schemes with parameter-row polymorphism and variadic positional sequences. Each pack carries:

- Named parameter types and constraints.
- Positional types and arity constraints.
- Required and defaulted parameters.
- Latent contextual requirements.

Infer these properties compositionally through nested wrappers. Preserve principal inference and decidable checking. Reject ambiguous argument resolution rather than guessing.

## Documentation inheritance

Preserve parameter identities through forwarding, including their descriptions, defaults, constraints, citations and source locations.

Completion, hover, generated documentation, REPL inspection and MCP consume the inferred parameter interface. A wrapper requires no duplicated parameter documentation. Local documentation may override inherited descriptions.

Documentation is metadata and does not participate in type equality.

## Table functions

Variadic column parameters become a special case:

```rupam
count(t, ...keys) :=
  t |> summarize(n := n(), by = keys)
```

```rupam
sales |> count(region, year, missing = skip)
```

Column resolution and missing-policy propagation use the existing contextual requirement system.

## Implementation

Extend the grammar, function schemes, constraint solver, argument matching and elaboration.

Resolve statically known packs during elaboration without introducing new Core primitives. Investigate whether unresolved higher-order packs require additional representation.

Use the same parameter interface for checking, completion and documentation.

## Acceptance criteria

- Multiple independently inferred parameter packs.
- Vector packs and record packs.
- Nested forwarding.
- Automatic signature subtraction.
- Inherited documentation and citations.
- Preservation of defaults and contextual requirements.
- Static rejection of unknown, duplicate and ambiguous arguments.
- Semantic equivalence across dialects.

## Decisions

The author settled these on 2026-12-30.

**Two kinds.** A pack is many of the same thing, unnamed, which is a vector, or named options, which
is a record. There are no tuple packs: unnamed extras of different types are an error whose fix asks
for their names. Without an annotation the type is inferred.

| Annotation | Pack |
|---|---|
| `...xs: [Int]` | any number of unnamed arguments of one type |
| `...keys` | any number of columns, with or without a new name |
| `...names: {...new}` | any number of columns, each with a new name |
| `...args: {method: String}` | named options |

**Named columns.** Settled on 2026-12-31. Things with names are a record, so a pack that takes only
named columns has a record type of any fields. Where a pack goes decides the label of its arguments:
`:=` where they become columns, `=` where they become options. `rename` in the library is the first
to use it: `rename(t, ...names: {...new}) := t |> select(..., ...names)`.

**Several packs.** A named argument goes to the pack that accepts it, and is qualified as
`pack.name` when two do. Unnamed extras go to the one vector pack. A second vector pack is given
whole, by name, as in `colours = ["red"]`. There is no separator syntax.

**Each column of a pack.** Settled on 2027-01-01. `...map(names, fn(k) ...)` goes over the columns of a
named pack: `k.column` is the caller's column with that name and `k.value` is what was given. The
results keep their names, so `mutate(...map(fill, fn(f) f.column ?? f.value))` is
`mutate(cases := cases ?? 0)` for `fill = {cases = 0}`. `filter` drops the names of a `map` result
only; `filter(x := a > 1)` written by hand stays an error.

**Forwarding.** A pack may be passed on only to a function the checker can see, not to a function
parameter. `run(f, ...args) := f(...args)` is an error.

The proposed pack qualification syntax is `pack.parameter`. All new syntax in this brief is proposed, rather than implemented.
