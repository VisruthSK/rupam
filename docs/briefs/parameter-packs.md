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

Multiple positional packs require explicit boundaries when their partition cannot be inferred uniquely.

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

Infer these properties compositionally through nested wrappers and higher-order functions. Preserve principal inference and decidable checking. Reject ambiguous argument resolution rather than guessing.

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
- Homogeneous and heterogeneous variadic arguments.
- Nested and higher-order forwarding.
- Automatic signature subtraction.
- Inherited documentation and citations.
- Preservation of defaults and contextual requirements.
- Static rejection of unknown, duplicate and ambiguous arguments.
- Semantic equivalence across dialects.

## Open decisions

Determine the syntax for explicitly delimiting multiple positional packs, the annotation syntax for polymorphic packs and the inference restrictions needed to preserve principality.

The proposed pack qualification syntax is `pack.parameter`. All new syntax in this brief is proposed, rather than implemented.
