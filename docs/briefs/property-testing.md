# Property-based testing of the whole language

**Status:** Not started; step 5 of `0.0.0-alpha.2`. It needs
[pull request 9](https://github.com/VisruthSK/rupam/pull/9)'s checker; build its generators against the
smaller checker ([pull request 12](https://github.com/VisruthSK/rupam/pull/12)) when that lands.

## Objective

Every semantic rule is checked on generated programs and data, not only on
hand-written fixtures. A disagreement between the reference evaluator, dplyr
and Polars, or between a rule and its inverse, is found by a generator and
shrunk to a minimal pending fixture. This is how Rupam keeps its promise
that one program means one thing on every target.

Read first: `docs/spec/conformance.md`, `test/differential/differential.ml`
(QCheck generators already in use), `docs/spec/guarantees.md`, `AGENTS.md`.

## Where it stands

`test/differential` generates scalar, vector and table-pipeline programs with
QCheck and compares the reference evaluator with both targets: 150 scalar
programs and 60 pipelines per run. `test/unit/tabular_test.ml` checks the CSV
reader against the tokenizer and a regex grammar. These programs are small,
untyped by construction (many rejected by the reference), and do not shrink
to fixtures.

## Design

1. **Type-directed generators.** Generate well-typed programs from the type
   rules, not raw syntax, and only programs that check. Use typed holes:
   pick a target type, then choose a rule that produces it. Cover helpers,
   every verb in [Tables](../spec/tables.md), missing policies, joins and
   order. Schemas and data come from the same generator, including missing
   values, ties, empty groups, extremes and Unicode.
2. **Properties, each one line of spec:**
   - targets agree with the reference evaluator, under the conformance
     comparison rules (tie blocks, tolerances, multisets);
   - extracting an expression into a helper, or inlining a call, changes
     nothing (principal types);
   - checking order never changes a scheme;
   - format, parse and print round-trip (`Format.program`);
   - `:save` then reload checks to the same schemas;
   - a windowed result's pages equal the published whole;
   - the CSV reader equals Arrow's reader bit for bit (the columnar copy);
   - a lock read equals a session read.
3. **Shrinking to fixtures.** A failure shrinks to the smallest program and
   data, and `scripts/dev fixture` writes it as a pending conformance case
   with the observed outcomes. The case is then fixed or the spec decided.
4. **Budgets.** Run small counts in `scripts/dev check` (seconds), larger in
   `@integration`, and a long run nightly in CI with a random seed, reporting
   the seed. Every reported seed reproduces exactly.
5. **Fuzzing the edges.** Coverage-guided fuzzing for the parsers (Rupam
   source, CSV, Parquet footers and pages, Arrow IPC). Use Crowbar with AFL
   (OCaml) for the source and file parsers, and libFuzzer for the C kernels
   (`tabular_stubs.c`, BLAKE3 glue).

## Tools

- [QCheck](https://github.com/c-cube/qcheck), already a dependency: the
  generators and shrinking.
- [Crowbar](https://github.com/stedolan/crowbar): property tests driven by
  AFL, for the parsers.
- [libFuzzer](https://llvm.org/docs/LibFuzzer.html) for the C stubs, run on
  Linux CI.
- [Hypothesis](https://hypothesis.readthedocs.io/) can generate data frames
  for the Polars side, if a Python-only generator is simpler there.
- [B2T2](https://github.com/brownplt/B2T2): its example programs become
  fixed seeds and acceptance cases (see the roadmap).
- [Rupam's own MCP](../spec/agent-interface.md): a fuzzing agent can submit
  generated programs through the session protocol and report failures. Do
  this after the session protocol lands.

## Done

- Generators cover every verb and expression form in the spec, and at least
  90% of generated programs check.
- Every property above runs in `scripts/dev check` and nightly.
- At least one real disagreement has been found, shrunk to a fixture and
  fixed. If none is found, report the counts run.
- `scripts/dev check`, the native Windows suite and CI are green.
