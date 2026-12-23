# Rupam engineering

The language specification defines semantics; implementation shortcuts do not. Resolve ambiguities explicitly and update the specification when semantics change.

Talk to the author before any real design work: new or changed semantics, language features, architecture, module boundaries, public interfaces, protocols and file formats, or a brief's plan that does not work as written. Bring the problem, the options and a recommendation, and wait for the decision. Do not settle a design question by implementing one answer.

## OCaml

- Give every library module an explicit `.mli`. Keep APIs small; hide mutable representations and enforce invariants through abstract types and checked constructors.
- Avoid stringly typed data. Use OCaml types for domain concepts, identifiers, states, effects, diagnostics and protocol messages. Encode invariants in variants, records and abstract types wherever that rules out invalid states or makes the code clearer. Match closed variants exhaustively.
- Keep strings for text. Parse and validate external representations at the boundary, carry typed values internally and render them at the output boundary. Never derive semantics from diagnostic text, rendered output or ad hoc source scanning.
- Keep mutation local and resources session-owned. No mutable global session state. Isolate speculative inference; failed, cancelled or superseded work must not corrupt committed state. Bracket resource lifetimes.
- Prefer maintained libraries and direct implementations over custom infrastructure or speculative abstractions.

## Compiler and execution

- One checker, one typed Core, one authoritative definition of each semantic rule. Preserve resolved identities, spans, scopes, row domains, refinements and obligations. Generate native code through typed Core, host ASTs and printers; never re-infer semantics in backends or clients.
- Use the terms in [Phases](docs/spec/overview.md#phases): static checking,
  checked execution in a session, and unchecked execution of a target program.
- Code generation erases every dynamic check. The analyst develops
  interactively, with static checking and checked execution. Target programs
  run no checks and carry almost no overhead: they
  assume data like the data they were developed on. This is settled and is the
  point of the design. Do not report the unchecked execution of a target program
  as a bug, a gap, an inconsistency or an open question, and do not offer to add
  dynamic checks to one.
- Preserve specified missingness, alignment, cardinality, ordering, numerical behavior, guarded evaluation and effects across targets. Discharge obligations only with sound evidence; never silently substitute backend defaults.
- Keep diagnostics structured; distinguish mechanical fixes from analytical decisions. Derive documentation and protocol schemas from authoritative declarations.

## Performance

- Evaluate each binding once per valid revision. Cache evidence against exact dependencies; invalidate selectively. Bound caches and queues; release unreferenced results.
- Use native vectorized operations and Arrow transport; avoid unnecessary scans, copies, boxing and materialization. Completion and scrolling must not execute analysis.
- Keep hot traversals stack-safe. Coalesce edits, cancel stale work and keep expensive operations off the UI loop. Respect FFI ownership, GC rooting and runtime-lock rules.
- Profile representative native builds before optimizing. Measure allocations, latency and memory separately from backend execution. Defer domain parallelism until after MVP; then use bounded Domainslib pools and deterministic merges.

## Editing

- Edit source with the Edit tool or `scripts/dev edit`, which reads raw old and new blocks from standard input (`--check` prints the diff instead). Never embed source in another language's string literals: their escapes silently rewrite it.

## Verification

- Run the project's development checks and relevant integration tests. Test invariants, failure atomicity and cancellation. Use expect tests, round trips and property-based differential tests against the reference evaluator.
- Record unsupported semantics as pending conformance cases. Never weaken guarantees, suppress failures or promote unverified outputs. Report actual test and benchmark results.

## Formal verification

- From alpha.4, every new construct gets formal semantics in `formal/`.
  Changes to existing semantics regenerate their definitions, existing
  proofs keep passing, and unproved obligations are tracked explicitly.
  Document every trusted dependency and assumption.
- Prove whatever is small enough to prove when it lands; design new
  grammars with their proofs in mind.

## Pull requests

- Every description starts with a short, plain summary of what the pull
  request does and why, with no filler.
- A section on the changes that matter follows. Its first subsection covers
  changes to the specification and to semantics: programs newly accepted or
  rejected, and changed results, diagnostics or generated code.
  Implementation details go in a separate, later section.
- Never merge a pull request with an open design decision. The author settles
  each one first, and the pull request and the specification record the answer.
  List any that remain in the description and keep the pull request a draft.

## Website

- The author writes every word of prose on the website and in the user documentation. Agents build the site, its components and the reference generator, and never write or edit that prose.
