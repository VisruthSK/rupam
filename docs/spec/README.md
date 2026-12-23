# rupam specification

rupam is a statically typed language for data analysis that compiles to R and
Python. This directory specifies the language. The rest of `docs/` describes
the current implementation; [the roadmap](../roadmap.md) orders the work
between them.

| File | Contents |
| --- | --- |
| [Overview](overview.md) | scope, the phases of a program, and rules that apply everywhere |
| [Syntax](syntax.md) | lexical rules, grammar, precedence, literals, patterns |
| [Types](types.md) | inference, shapes, optional values, numbers, sign refinements, user types, dates |
| [Missing values](missing.md) | the missing-value policy |
| [Tables](tables.md) | tables, verbs, column names, keys, joins, reading and writing |
| [Standard library](stdlib.md) | functions available in every dialect |
| [Contracts](contracts.md) | data-dict contracts and validation |
| [Dialects](dialects.md) | code generation and target programs |
| [Tooling](tooling.md) | REPL, viewer, diagnostics, deferred editor support |
| [Session](session.md) | session ownership, targets, saving, taps, revisions, evidence, responsiveness |
| [Runtime](runtime.md) | Arrow boundary, adapters, versions, supported versions, distribution |
| [Notebook](notebook.md) | deferred reactive notebook |
| [Agents](agent-interface.md) | session model, effects, data exposure, session protocol, MCP server |
| [Projects](projects.md) | `rupam.toml`, environments, locks, command line |
| [Performance](performance.md) | interactive cost, native execution and compiler optimisation |
| [Guarantees](guarantees.md) | properties every rupam program has |
| [Conformance](conformance.md) | how results are compared and what else is tested |
| [Conformance cases](cases.md) | the required cases, generated from the fixtures |
| [Development](development.md) | build, stage dumps, diagnostic catalogue, tests, tracing, dependencies |
| [Future](future.md) | deferred features |

**Experimental** marks a feature that may be removed. **Deferred** marks a
feature that is specified but not scheduled.
