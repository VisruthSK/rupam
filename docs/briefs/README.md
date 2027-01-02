# Briefs by milestone

Each brief is a self-contained task for one pull request or one stack. The
[roadmap](../roadmap.md) orders them; this page groups them.

## 0.0.0-alpha.3: the full grammar

- [The full transformation grammar](transformation-grammar.md)
- [Enums, newtypes and `parse_enum`](enums-and-newtypes.md)
- [A self-defining statistical language](self-defining-language.md) (high priority)
- [Nested data](nested-data.md): records and vectors in cells, and JSON
- [Core names only primitives](core-library-functions.md): one form for every library function
- [Inferred variadic parameter packs](parameter-packs.md): `...name` parameters; the column case comes first
- [Constants that work everywhere](constants.md): evaluate what uses no data, and report certain failures early
- [Fast property testing of definitions](definition-testing.md)
- Scheme simplification for deep helper chains, done
  ([performance brief](performance-remaining.md#deep-helper-chains))
- [Portable numeric interpolation formats](numeric-format-grammar.md) and their
  [allocation limits](interpolation-allocation.md)
- [Unicode in source](unicode-source.md)

## 0.0.0-alpha.4: the language as an interface, and fast files

- Fast files and fast results: [lazy execution](https://github.com/VisruthSK/rupam/blob/lazy/docs/briefs/lazy-execution.md)
  and [instant open](https://github.com/VisruthSK/rupam/blob/lazy/docs/briefs/instant-open.md) on [stack 17](https://github.com/VisruthSK/rupam/stack/17); [parallel ingestion](parallel-ingestion.md)
- [A memory-safe native layer](native-safety.md), and the proposed
  alternative, [a portable Rust data layer](portable-data-layer.md)
- [Interactive performance](interactive-performance.md)
- [Fix what the benchmark suite measured](performance-fixes.md)
- [Results that exploit what the compiler knows](result-architecture.md)
- [The language as an interface](language-interface.md)
- [Comments, API documentation and notebook narrative](comments-documentation-notebook.md): the notebook part is for 0.2.0
- [The website](website.md)

## 0.0.0-alpha.5: agents and the browser

- [Separate the compiler from the platform](compiler-platform-separation.md)

## 0.1.0-beta.0: one body of semantic knowledge

- [Environment setup](environment-setup.md): `rupam env`, through uv and renv

## 0.1.0-beta.1: broadly useful

- [Detached sessions](detached-session.md)

## Not tied to a milestone

- [Typed IR for checked literals](typed-ir-literals.md) (#54; stringly typed follow-ups)

- [Performance: what is left](performance-remaining.md), apart from deep helper
  chains in alpha.3
