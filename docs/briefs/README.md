# Briefs by milestone

Each brief is a self-contained task for one pull request or one stack. The
[roadmap](../roadmap.md) orders them; this page groups them.

## Review of the stack through PR #55

- [Read the file that was checked](checked-input-paths.md)
- [Keep sibling inputs portable](relative-input-paths.md)
- [Bound reference regex matching](reference-regex-cost.md)
- [Control interpolation allocation](interpolation-allocation.md)

## 0.0.0-alpha.3: the full grammar

- [The full transformation grammar](transformation-grammar.md)
- [A self-defining statistical language](self-defining-language.md) (high priority)
- Scheme simplification for deep helper chains, with its proof
  ([performance brief](performance-remaining.md#deep-helper-chains))

## 0.0.0-alpha.4: the language as an interface, and fast files

- Fast files and fast results: [lazy execution](https://github.com/VisruthSK/rupam/blob/lazy/docs/briefs/lazy-execution.md)
  and [instant open](https://github.com/VisruthSK/rupam/blob/lazy/docs/briefs/instant-open.md) on [stack 17](https://github.com/VisruthSK/rupam/stack/17); [parallel ingestion](parallel-ingestion.md)
- [A memory-safe native layer](native-safety.md), and the proposed
  alternative, [a portable Rust data layer](portable-data-layer.md)
- [Interactive performance](interactive-performance.md)
- [Fix what the benchmark suite measured](performance-fixes.md)
- [Results that exploit what the compiler knows](result-architecture.md)
- [The language as an interface](language-interface.md)
- [The website](website.md)

## 0.0.0-alpha.5: agents and the browser

- [Separate the compiler from the platform](compiler-platform-separation.md)

## 0.1.0-beta.1: broadly useful

- [Detached sessions](detached-session.md)

## Not tied to a milestone

- [Typed IR for checked literals](typed-ir-literals.md) (#54; stringly typed follow-ups)

- [Performance: what is left](performance-remaining.md), apart from deep helper
  chains in alpha.3
