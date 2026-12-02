# Performance

Rupam's interactive and standalone execution paths share the language semantics in [Guarantees](guarantees.md). Optimisation must preserve evaluation scope, missingness, order, exact integers, diagnostics and effect boundaries.

## Cost of an interaction

- Completion and type inspection use the checked prefix and its schema. Opening a menu, moving the cursor or inspecting settings must never evaluate an expression or scan a dataset.
- A session reads an input once. Checking again reuses its snapshot while the
  file's size, times and identity are unchanged; otherwise the bytes are read
  again. Completion uses only snapshots the session already holds, so it never
  opens an input. These are observations: `rupam lock` and `rupam compile`
  always read the bytes.
- Each submitted binding has an identity. Evaluate it once per valid revision. Reuse unchanged dependencies when compiling a draft. Cache evidence against its exact inputs, stage and environment, and invalidate only affected entries.
- Keep public table results columnar across process boundaries. Reuse Arrow buffers when their representation and lifetime permit it. Account for conversion when a host has a different representation. Fetch visible batches and columns, format cells at paint time, and release mappings when their last consumer closes.
- Binding a table that is not materialised costs its row count and the columns it computes; showing it costs the rows shown. Fetch windows off the input loop.
- Scrolling a published result performs no analysis. Run expensive compilation, scans and sorts outside the terminal event loop. Coalesce live edits, cancel superseded work and reject stale replies before publication. Preserve input focus and the last good grid throughout.
- Lower ordinary table operations to native vectorised expressions. Share repeated pure computations where scope and evaluation order permit. Discharge checks once at the earliest sound boundary. Retain runtime checks whose obligations depend on effects or unstable reductions.

## Throughput

Ingestion, snapshot hashing, inference and scans aim for the hardware's
limit, not a fixed speed. Measure each against a raw sequential read of the
same file on the same machine, cold and warm, and report the fraction of that
ceiling achieved; a gap is a defect to explain or remove. Snapshot hashing
targets 5 GB/s cold on storage that can deliver it, using every SIMD kernel
and core available on each release platform.

## Implementation evidence

Exercise a cold session, a warm edit, repeated inspection, a wide table, a deep scroll and cancellation during a grouped computation. Record work at each boundary: checker invalidations, worker submissions, input scans, Arrow bytes copied, retained mappings, allocations and formatted cells. Compare full typed results alongside these observations. Separate host execution, compiler time, transport and terminal paint so an improvement in one cannot conceal a regression in another.

## Parallelism (deferred until after the MVP)

Run independent work on OCaml 5 domains through a `domainslib` task pool, never
hand-spawned domains or a custom pool. Each task returns its evidence or
structured diagnostic, and results merge in a deterministic order, never in
completion order.

| Work | Benefit |
| --- | --- |
| full-snapshot validation and contract checking | high on large datasets |
| independent proof obligations | high for expensive checks |
| column profiling for the viewer | high on wide tables |
| differential conformance tests | high |
| independent analytical branches | potentially high |
| dataset hashing | moderate; bounded by storage |
| type inference, logical optimisation, terminal rendering | low |

## OxCaml and Flambda 2

First compare an unchanged native compiler built with the stock OCaml toolchain and a compatible OxCaml toolchain using Flambda 2. Record compiler revision, optimisation flags, dependency compatibility, build time, executable size, allocations and profiles on identical workloads. Speedups in Rupam's OCaml stages must be measured separately from time in R, DuckDB and terminal I/O. Keep normal builds and conformance available on supported platforms during evaluation. [OxCaml compiler documentation](https://oxcaml.org/documentation/)

If profiles identify boxing in an OCaml loop, try unboxed numbers or products in that loop. For short-lived parser or layout scratch space, investigate local allocation. Preserve explicit ownership of Arrow buffers across the FFI and across worker lifetimes. Adopt representation changes only with a demonstrated benefit and a tested toolchain on the affected platforms. [Unboxed types](https://oxcaml.org/documentation/unboxed-types/intro/) · [Local allocation](https://oxcaml.org/documentation/stack-allocation/intro/)
