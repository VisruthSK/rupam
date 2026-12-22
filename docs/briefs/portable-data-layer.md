# A portable Rust data layer for Rupam

**Status:** Proposed alternative to the Talon-retaining native-safety plan; `0.0.0-alpha.4`, items 4–7.  
**Date:** 8 December 2026.  
**Decision requested:** Evaluate and, where the acceptance criteria are met, replace Talon's readers and the associated native infrastructure with a shared Rust data layer, statically linked on desktop and compiled to WebAssembly for the browser. Establish browser portability in alpha.4; retain the full browser milestone in alpha.5.

## Objective

Make opening, checking, locking and viewing a dataset cost as little as the hardware permits. Preserve Rupam's semantics, deterministic diagnostics, bounded resource use and independence from analytical execution engines. Keep the compiler in OCaml. Any later OxCaml adoption must preserve the separately tested browser compiler path; native OxCaml compilation alone does not establish wasm_of_ocaml compatibility.

PRs [5](https://github.com/VisruthSK/rupam/pull/5), [14](https://github.com/VisruthSK/rupam/pull/14) and [15](https://github.com/VisruthSK/rupam/pull/15) establish the baseline: remove embedded database infrastructure, parallelise inspection and fetch results on demand. Keep those changes. The question for alpha.4 is whether the new Rust library can also eliminate the permanent Talon fork and the format-specific code around it.

This is an amendment to the [native-safety brief](native-safety.md), not a new milestone. Its proposed verification boundary must be approved explicitly if native codecs remain. Read it alongside the [roadmap](../roadmap.md), [parallel ingestion](parallel-ingestion.md), [instant open](https://github.com/VisruthSK/rupam/blob/lazy/docs/briefs/instant-open.md), [tables](https://github.com/VisruthSK/rupam/blob/tidypolars-dialect/docs/spec/tables.md), [projects](https://github.com/VisruthSK/rupam/blob/tidypolars-dialect/docs/spec/projects.md) and [guarantees](https://github.com/VisruthSK/rupam/blob/tidypolars-dialect/docs/spec/guarantees.md). Use the specifications at the implementation's pinned revision if the branches differ.

## Proposed decision

Prefer a Rust implementation of the native data subsystem assembled from maintained format libraries and small Rupam-specific kernels. Do not port Talon line for line. Do not embed Polars, DataFusion or DuckDB. External workers remain responsible for analytical execution.

Start with Apache's `parquet` crate for Parquet, Apache Arrow IPC and `polars-arrow` as competing IPC candidates, and `csveee` as a candidate CSV scanner. Use reference Zstandard as the production performance baseline. If a general-purpose reader cannot preserve the current selective I/O or resource behaviour, retain a specialised adapter and use an upstream format-definition or decoding library instead.

Raven's architecture and future scientific-computing work are not reasons to remove Talon. Its hard fork is the issue: a dependency update does not automatically maintain Rupam's fork, and the project must maintain its own format extensions. Rust adoption gives Rupam access to a larger file-format ecosystem. Removal is worthwhile only if it reduces the code Rupam owns without increasing the total engineering and verification burden disproportionately.

## Scope and division of responsibility

| OCaml | Rust native data layer |
| --- | --- |
| Parsing Rupam programs, inference and typed Core | CSV structure and field classification |
| Requirements, contracts and semantic evidence rules | Parquet metadata and selective column decoding |
| Session, revisions, locks and publication policy | Arrow IPC metadata, bounded reads and cache writes |
| Code generation and host orchestration | Hashing, compression, file I/O, buffer ownership |
| Deciding which evidence discharges a requirement | Computing the requested observations and returning diagnostics |

Rust may implement efficient representations of evidence accumulators. OCaml still determines what facts mean and when they justify a checked program. Do not add a second type checker, a general query engine or a parallel copy of the Session in Rust.

Use a shared computation crate with separate desktop and browser adapters, and one native archive linked by Dune. Internal modules suffice for the individual formats. Keep OS I/O, threads, OCaml runtime bindings and browser bindings out of the computation core. Introduce a dependency only where it replaces work or satisfies an observed requirement. Build both adapters from the first prototype rather than retrofitting portability after the native migration.

### Interface

Expose coarse operations rather than cells or individual compressed pages. The following names describe capabilities, not a proposed stable ABI:

```text
inspect(input, options, evidence_requests, cancellation) -> inspection
open_result(input, limits) -> result_handle
read_viewport(handle, row_selection, columns, limits) -> bounded_batch
scan_evidence(handle, evidence_requests, cancellation) -> observations
build_cache(input, schema_policy, limits, cancellation) -> cache_artifact
close(handle)
```

An inspection includes schema candidates, presence, counts, bounds, diagnostic locations, coverage and snapshot identity or an explicitly pending digest. Return structured errors. Distinguish unavailable evidence from a failed requirement and from an unsupported format.

The following ABI requirements apply to desktop builds. Rust owns native resources and working buffers. Small evidence values may be copied into OCaml; large results use a checked bulk interface or explicitly owned buffers. Release the OCaml runtime lock during long native calls. Keep callbacks out of the ABI. Panics must not unwind through it; catching a panic is not a guarantee against aborts or memory faults. Cancellation, concurrent close, finalisation, integer conversions, allocator ownership and Bigarray lifetime all require tests and safety arguments. Dune, Cargo and the Windows linker must agree on the target ABI.

## Dependencies to evaluate

| Area | First candidate | Alternative or fallback |
| --- | --- | --- |
| CSV parser | [csveee](https://github.com/ackxolotl/csveee) | Port the existing fused kernel using checked SIMD |
| SIMD | [fearless_simd](https://docs.rs/fearless_simd/) | [pulp](https://docs.rs/pulp/) |
| UTF-8 | Standard library | [simdutf8](https://docs.rs/simdutf8/) |
| Decimal conversion | Standard `f64` parsing | [fast-float2](https://docs.rs/fast-float2/), if faster |
| Parquet | [Apache parquet](https://docs.rs/parquet/) | [polars-parquet](https://docs.rs/polars-parquet/), or format-only crate |
| Arrow IPC | [arrow-ipc](https://docs.rs/arrow-ipc/) and [polars-arrow](https://docs.rs/polars-arrow/) | [polars-arrow-format](https://docs.rs/polars-arrow-format/) plus bounded range adapter |
| Hash | [blake3](https://docs.rs/blake3/) | Current implementation as a comparison oracle |
| Zstandard | [zstd](https://docs.rs/zstd/) | [ruzstd](https://docs.rs/ruzstd/); [zstd-rs](https://docs.rs/zstd-rs/) if mature enough |
| LZ4 | [lz4_flex](https://docs.rs/lz4_flex/) | Reference LZ4 bindings |
| Snappy | [snap](https://docs.rs/snap/) | Existing implementation pending evaluation |
| Gzip | Reader's existing `flate2` integration | [libdeflater](https://docs.rs/libdeflater/) for complete pages; [zlib-rs](https://github.com/trifectatechfoundation/zlib-rs) |
| Parallel work | [rayon](https://docs.rs/rayon/) or bounded standard threads | Existing OCaml scheduler during migration |
| I/O | Standard positional reads | [compio](https://github.com/compio-rs/compio) if justified by profiles |

The following are target-specific selection constraints, not claims that the complete dependency graph has already been built.

| Component | Desktop | Browser release baseline |
| --- | --- | --- |
| Apache Parquet and Arrow IPC | Minimal pinned features | Same reader and format semantics; compile and execute the selected features in a browser |
| Polars Arrow or format-only crates | Competing IPC candidate | Eligible only after the exact dependency closure passes browser tests |
| csveee | Evaluate the fused reader | Reuse its parsing core only if independent of OS I/O and threads; otherwise prefer a shared Rupam scanner |
| Portable SIMD | Runtime native dispatch | Scalar first; separate SIMD128 build after testing |
| BLAKE3 | Official crate, optionally parallel | Official crate, incremental scalar or `wasm32_simd` |
| Reference Zstd | Vendored C through Rust bindings | Same decoder compiled for wasm32 with patched allocator shims; test a pure-Rust fallback if necessary |
| LZ4 and Snappy | Checked Rust implementations | Same checked implementations |
| Gzip | Reader's integrated codec, optional libdeflater | Reader's portable codec (for example miniz_oxide or zlib-rs); libdeflater only if independently justified |
| Scheduling | Bounded native pool | Serial worker by default; optional shared-memory or independent-worker parallelism |
| File reads | Positional OS reads, optional Compio | Blob ranges, worker-local OPFS, or explicitly supported remote ranges |
| Bindings | Thin C ABI, Dune | wasm-bindgen and a small JS bridge to OCaml WasmGC |

Do not install the entire table. Select a single implementation of each production operation; alternatives are experiments or independent test oracles. Pin exact versions, disable irrelevant Cargo features, inspect the unified feature graph and record the linked footprint. Evaluate release activity, security response, public API stability, licensing and reachable unsafe paths at selection time. A new crate's benchmark or proof count is not evidence of production maturity.

## CSV

Rupam needs a strict lexical fold, rather than a conventional reader that eagerly produces a dataframe. A parser should feed field spans into a mergeable accumulator without constructing strings or values that inspection does not require. Keep the lexical grammar, special-token policy, exact integer range, source positions and type candidate rules in one Rupam-owned definition.

`csveee` is worth testing before porting the existing scanner. It implements the same broad fused parallel model discussed in the ingestion brief. Its callback interface, bounded ring buffers, selectable parser and strict quote mode are relevant. Its repository also describes speculative chunk parsing. Check whether callbacks expose the original field spelling and quotation status and whether raw input can be hashed before any in-place changes. If the API does not provide that, request a narrow upstream extension. Do not build a second parsing pass solely to adapt the library.

Speculative callbacks must be free of externally visible effects. They may produce local candidate evidence, but cannot publish diagnostics, append final cache records or increment global counts until the selected parse is known. Hash the original chunk once, independently of speculation. Compare accepted grammar, earliest diagnostic and line/byte locations against the current scalar oracle on malformed inputs as well as valid data.

If the library cannot satisfy this interface without a substantial fork, or its parser cannot be separated from desktop I/O and scheduling, port the existing fused scanner as a portable buffer-processing core. Avoid maintaining distinct desktop and browser lexical grammars. Evaluate checked portable SIMD, prefix-XOR or carry-less multiplication, batched field classification, and a scalar fallback. Keep already-settled string columns cheap. Avoid converting decimal text unless a requested observation or cache write requires its value.

### Columnar conversion

A single pass over input storage does not imply a single pass over every byte in memory, or a single-pass typed writer under unrestricted inference. For example, a column beginning `1.500`, `2.000` may later contain a nonnumeric token. If the final inferred type is String, the earlier spelling must survive.

Use explicit schemas for direct typed conversion. For inferred inputs, compare three approaches: staging raw string batches, retaining field spans into a bounded disk-backed source, and selectively reparsing only columns whose final type requires it. No unbounded raw-field retention. Charge all temporary writes, rereads and conversions to the benchmark. Commit cache artifacts only after final schema, diagnostics and source identity are settled.

Before replacing worker readers, compare the converted output with each active dialect's standalone reader, including bit-level floating-point agreement wherever the specification requires it. Test missing tokens, quoted empties, exponent and integer boundaries, signed zero, subnormals, dates, UTF-8 and lexical forms that deliberately remain strings.

## Parquet

Prototype Apache `parquet` without its default features. Its [direct Parquet API](https://docs.rs/parquet/latest/parquet/) exposes metadata and column readers without requiring Arrow record batches. [`ChunkReader`](https://docs.rs/parquet/latest/parquet/file/reader/trait.ChunkReader.html) permits custom positional access. Test a minimal build with only the required codecs and integrity checks. Start with the public APIs of a pinned release; do not enable an experimental interface merely to avoid a small adapter.

Read and validate the footer, map requested observations to row groups and column chunks, then decode only where required. Prefer batch decoders over per-value loops; combine null/NaN/range inspection with the decoded-value pass. Schedule by independent chunks and bounded decoded bytes rather than one task for every page. Reuse codec contexts and working buffers. Compare fixed-width, dictionary, delta and run-length encodings on the actual supported types, not only primitive numeric fixtures.

Investigate a shared range reader for hashing and page decoding. A footer-first plan followed by a sequential byte sweep can avoid rereading data ranges, but the implementation must account for footer reads, non-contiguous chunks, chunks exceeding the ring budget and library-internal buffering. Instrument physical bytes read and peak retained memory before claiming one-pass behaviour.

### Metadata is not proof of arbitrary contents

Parquet statistics can support pruning and, under appropriate assumptions, evidence. A hash of a file does not establish that its metadata truthfully describes its values. Define which observations may rely on metadata from a conforming writer and which require decoding. Missing, inexact or ambiguous statistics must yield unknown evidence rather than an optimistic fact. Where the pinned Parquet specification and reader support explicit NaN counts, evaluate whether they remove unnecessary floating-point scans under the declared trust policy. A claimed absence of NaN cannot be derived merely from finite min/max values.

Test inconsistent counts, corrupt footer lengths, unknown codecs, invalid dictionaries, truncated pages, extreme uncompressed sizes and metadata/data disagreement. Resource limits apply before allocation. If the public reader cannot enforce required budgets early enough, a checked range/page adapter or upstream change is needed.

## Arrow IPC and the viewer

Evaluate Apache Arrow IPC first for a stable reader/writer stack, and Polars' low-level Arrow crate for projection and range access. The latter's [IPC file reader](https://github.com/pola-rs/polars/blob/main/crates/polars-arrow/src/io/ipc/read/file.rs) exposes batch selection, column projection and a row limit. These options do not by themselves establish that the reader avoids I/O or decompression for skipped rows. Instrument actual bytes and allocation.

The important workload is a narrow viewport in a wide, potentially enormous result. Benchmark deep scrolling, row selection through sort/filter index views, string offsets, dictionary arrays, compressed buffers and multiple live result handles. A batch-level limit is insufficient if the entire compressed buffer must be decoded for a few visible cells. Control the batch size when writing internal results; preserve zero-copy access for uncompressed, suitably aligned buffers where ownership permits.

If both full readers regress this workload, use generated Arrow FlatBuffers definitions from `polars-arrow-format` with a narrow range adapter. This preserves the distinctive parts of the current viewer without retaining Talon's metadata parser. Validate offsets, lengths, dictionary references, null bitmaps, string ranges and UTF-8 before constructing arrays or exposing views. Treat every external worker artifact as potentially malformed.

Do not adopt two Arrow array implementations in production without measuring the cost of their duplicate dependencies and conversions. It may be cheaper to use one implementation for cache writing and a format-only reader for the viewport. Maintain external Arrow compatibility and avoid inventing a private columnar format in alpha.4.

## Compression

Performance-first does not require a single codec for every purpose. Existing Parquet files dictate the codec; internal caches permit a choice. Reference [Zstandard](https://github.com/meta/zstd) is the default benchmark and preferred production decoder if native dependencies are approved. Apache's [current codec implementation](https://github.com/apache/arrow-rs/blob/main/parquet/src/compression.rs) uses reusable bulk Zstd contexts; check that the selected release includes that implementation before duplicating it.

| Workload | Initial choice |
| --- | --- |
| Existing Parquet Zstd pages | Reference Zstd via `zstd` |
| Parquet LZ4_RAW | Checked `lz4_flex`, compare reference LZ4 |
| Parquet Snappy | `snap`, audit reachable unsafe routines |
| Parquet Gzip | Upstream reader codec; benchmark `libdeflater` on complete pages |
| Small or hot memory-mapped IPC results | Uncompressed |
| Large temporary IPC caches | LZ4 frame |
| Cold persistent caches | Compare low-level Zstd and LZ4 against uncompressed |

The [libdeflater API](https://docs.rs/libdeflater/) assumes bounded, preallocated buffers; it is a sensible candidate for page decoding, not a general streaming CSV solution. Prefer the upstream reader's own codec integration until profiling identifies a regression. Avoid carrying multiple native libraries for an insignificant codec share.

Browser use of the reference Zstd implementation is practical: [parquet-wasm's manifest](https://github.com/kylebarron/parquet-wasm/blob/main/Cargo.toml) demonstrates an Arrow/Parquet build with the C-backed Zstd bindings. It is a build precedent, not a lockfile to copy. In particular, [RUSTSEC-2026-0410](https://rustsec.org/advisories/RUSTSEC-2026-0410.html) describes memory corruption in the `zstd-sys` WebAssembly allocator shim on allocation failure, fixed in 2.1.2. The retrieved example pins 2.1.0; do not reuse that pin. Resolve a currently patched version compatible with the selected Arrow release and audit the resolved browser and native graphs independently. Exercise allocation failure, oversized windows and decompression limits in an actual browser. The [`zstd` feature documentation](https://docs.rs/crate/zstd/latest) notes that its `wasm` flag is now a compatibility no-op; it is not evidence of a successful build. Use the pinned crate's supported C-to-Wasm build procedure and verify the generated imports. The optional `thin` flag trades speed for size and should be benchmarked, not enabled reflexively. Disable internal native compression threading on the browser baseline; parallelise independent page work outside the codec if needed.

Parallelise at independent Parquet page/chunk or IPC-buffer boundaries. Reuse a decompressor per worker, cap decoded length and window memory, verify the actual decoded byte count and apply integrity checks required by the format. Reject invalid frames without publishing evidence. A safe wrapper around a C library does not prove that library safe.

For caches, measure write time, compression ratio, cold and warm read time, viewport amplification and the cost of decoding. Choose a simple policy from those measurements rather than tune codec parameters to one corpus. Compressed throughput must distinguish physical compressed bytes/s from logical decoded bytes/s.

## Snapshot identity, hashing and scheduling

Use official BLAKE3 and preserve the digest format. Prefer its ordinary API when sufficient; evaluate position-aware subtree hashing only if the ring scheduler needs it and tests establish equivalence across every chunk and final-tail boundary. Hash the original bytes, never normalised or decompressed representations.

Use one bounded native pipeline per inspection. A shared byte budget governs buffers in flight, compressed pages, decoded data, speculative accumulators and queued output. Do not run an unconstrained Rayon pool on top of an unconstrained OCaml pool or a simultaneously saturated worker. Start with synchronous positional reads and a persistent bounded compute pool; benchmark Compio if I/O queue starvation remains. Direct I/O is optional, not a semantic feature. Memory mapping is appropriate for immutable or controlled files, but truncation of an external mapped file can fault outside ordinary Rust error handling.

Publish provisional previews distinctly from fully inspected results. A pending digest cannot satisfy a lock. For strict evidence, ensure the bytes decoded and hashed belong to one coherent snapshot; an open handle and matching before/after stat values alone do not prove this against arbitrary concurrent in-place modification. Define the file-stability assumption or use a stable copy/snapshot protocol. Cache hits based on file identity are an interactive optimisation, not a replacement for strict byte verification. Bind all derived artifacts to parser version, options and snapshot identity, and publish them atomically. Cancelled or stale revisions cannot publish accepted evidence.

## WebAssembly portability (alpha.4)

The [alpha.5 roadmap](https://github.com/VisruthSK/rupam/blob/tidypolars-dialect/docs/roadmap.md) calls for wasm_of_ocaml, a DuckDB-Wasm execution worker, virtual inputs, exports in every target language and a playground. This proposal moves only the data-layer portability gate and the minimum integration needed to exercise it into alpha.4. Session modelling, the public browser interface, SQL lowering and the DuckDB-Wasm product integration remain in alpha.5. A desktop-only data layer that needs a second file-reader implementation in alpha.5 fails the architectural objective.

### Build and ownership model

Keep the semantic inspection API independent of the transport. The proposed workspace layout (names provisional) is:

```text
rupam-data-core       rlib; parsers, codecs, evidence folds, hashes
rupam-data-native     staticlib; native I/O, scheduler, OCaml ABI
rupam-data-web        cdylib; wasm-bindgen, browser range I/O, worker protocol
```

The core uses bounded byte buffers and logical source identities. It must not call `std::fs`, spawn standard Rust threads, depend on a native C ABI or access JavaScript globals. Define sequential chunk consumption for CSV and hashing, and a range-source abstraction for Parquet and IPC. Do not implement an asynchronous browser range source by blocking the JavaScript event loop inside a synchronous native reader. Use the upstream asynchronous reader where suitable, or a bounded range plan that fetches data before synchronous decoding. A synchronous OPFS-backed adapter in a dedicated worker is another option. If a candidate reader demands a complete in-memory file, reject it for the large-file path.

The [Rust target documentation](https://doc.rust-lang.org/rustc/platform-support/wasm32-unknown-unknown.html) explicitly states that filesystem operations and ordinary thread spawning do not work on this target. `cargo check` alone can miss such failures. Compile, link, instantiate and run each actual browser configuration. WASI or Emscripten builds may be useful for experiments but do not substitute for the browser target. Avoid globally enabling native CPU or linker flags in Cargo configuration; use target-specific features and separate invocations so feature unification cannot silently pull desktop facilities into the web artifact.

The desktop adapter continues to link with native OCaml. The web adapter compiles the same data core to ordinary linear-memory WebAssembly using `wasm32-unknown-unknown` and [wasm-bindgen](https://wasm-bindgen.github.io/wasm-bindgen/). [wasm_of_ocaml](https://ocaml.org/backstage?t=wasm) compiles the OCaml compiler to WasmGC; its managed objects are not Rust pointers. Keep the modules separate. Exchange compact structured metadata, diagnostics and evidence through a JS bridge, with explicit request IDs, revision IDs and owned byte buffers. The compiler receives a virtual-source handle rather than a desktop path. Do not create a second type checker or semantic evidence policy in JS.

Use a dedicated data worker for file access and CPU-intensive inspection. The browser compiler can run in its own worker or in an existing session worker, subject to responsiveness measurements. A future DuckDB-Wasm worker consumes compatible input or cache artifacts; it must not be required for Rupam's evidence calculation. Establish the actual OCaml-to-Rust bridge with one end-to-end inspection in alpha.4, not just an isolated Rust demo. Keep the bridge's transport internal until the Session protocol settles.

### Browser I/O and snapshot identity

For an uploaded file, use `File`/`Blob.slice()` and bounded `arrayBuffer()` calls. Never call `arrayBuffer()` on an entire arbitrary input. For repeated inspection or caches, use the origin private file system (OPFS) when available. The [synchronous access handle](https://developer.mozilla.org/en-US/docs/Web/API/FileSystemSyncAccessHandle/read) provides positional reads in a dedicated worker; it is not a desktop filesystem or a main-thread API. Use one owner per handle and a bounded cache quota. Fall back to Blob-backed input and ephemeral bounded storage, with a clear unsupported-operation diagnostic if persistence is required and unavailable. Do not require browser-specific user-visible filesystem APIs for core correctness.

Remote datasets are optional in alpha.4. If supported, require consistent ranges from one identified representation; validate response lengths, status, content ranges and version validators. A changed ETag or inconsistent range invalidates the inspection. For strict evidence, use immutable inputs or a stable staged copy when required; validators and URL identity do not replace content hashing. Keep the desktop snapshot-stability policy applicable to browser inputs. Compute the same BLAKE3 digest over original source bytes, in the same byte order, regardless of chunk sizes, staging or transport. If metadata and data require separate reads, account for both; hash-only reads may still dominate cold open time. The browser and desktop must not disagree on when a digest or an observation is sufficient to discharge a requirement.

Do not assume shared access to one OPFS file by both the Rust and DuckDB-Wasm workers. Test the chosen ownership and handoff protocol, including exclusive handle locks, flushing, quota exhaustion, cancellation and worker restart. Prefer immutable completed artifacts and explicit handoff over concurrent mutation. If a transfer requires an extra copy or staged write, measure it and include it in the latency budget. A cancelled or stale revision cannot commit evidence even if its worker completes later. Keep data local by default; network access is a separate, explicit source policy.

### Linear memory and large files

Wasm32 linear memory uses 32-bit addressing; a conventional module has an architectural maximum of 4 GiB per memory, and browsers may impose much lower practical limits. The supported dataset size must not equal the Wasm heap size. Use `u64` logical file offsets, row counts and cumulative byte counters. Convert to `usize` only for checked, bounded local allocations. Do not round-trip arbitrary 64-bit values through JS `Number`; use `BigInt`, a pair of words or an exact decimal representation for the protocol. Browser file APIs that accept numeric offsets still require explicit safe-integer validation. Reject ranges that cannot be represented by the selected transport.

Account for compressed input, decoded output, dictionary state, intermediate buffers, JS transfer copies, Wasm heap high-water and the separate OCaml and DuckDB heaps. Maintain a global browser budget as well as per-operation limits. A decompressor's advertised output size is untrusted. Check bounds and window requirements before allocating; use resource-limited decode paths and test failure. Metadata that exceeds its own budget must fail cleanly instead of defeating streaming. No dependency may silently buffer an entire file or unbounded record. Disk-backed staging remains quota-limited.

Prefer transferable `ArrayBuffer`s between workers when ownership permits, and avoid repeated conversions between Rust Arrow, JS Arrow and the compiler. A transferred JS buffer is not automatically zero-copy into Wasm linear memory. JS views into a Wasm heap may become invalid or stale when memory grows; either keep views short-lived under explicit lifetime rules or copy at the boundary. Provide explicit close/drop for handles. Cancellation is cooperative at bounded chunk/page boundaries; if worker termination is necessary, discard pending results and recover temporary artifacts. Neither a Wasm sandbox nor worker isolation proves that decoded values are correct.

### SIMD and parallelism

The required browser configuration is single-threaded, without `SharedArrayBuffer` or cross-origin isolation. Keep it responsive by running in a dedicated worker. It must produce identical accepted evidence, diagnostics and cache values to native builds. Enable SIMD128 in a separate feature-detected build where supported; do not load a SIMD-dependent module before checking the relevant browser capability. The [official BLAKE3 crate](https://docs.rs/blake3/latest/blake3/) supports `wasm32_simd`, which assumes SIMD support when enabled. Benchmark scalar and SIMD variants; AVX2/AVX-512 gains do not directly predict browser performance.

Shared-memory Rayon via [wasm-bindgen-rayon](https://github.com/RReverser/wasm-bindgen-rayon) is optional. Its documented setup requires cross-origin isolation, shared Wasm memory and toolchain-specific thread support. Confirm compatible COOP/COEP headers, secure context, worker loading, browser restrictions and pinned Rust tooling. Keep this configuration separate from the serial release artifact. Do not require nightly thread support for the default browser build. If shared memory is unavailable, independent workers processing disjoint chunks are another experiment; account for copies and duplicated heaps. For CSV, resolve quote state before committing speculative accumulators; for BLAKE3, preserve the correct ordered subtree merge. Bound total worker concurrency across ingestion, compilation and DuckDB-Wasm. Never make the main UI thread wait for a blocking worker join.

### Dependency selection and browser size

Apache Arrow/Parquet is the first candidate partly because [parquet-wasm](https://github.com/kylebarron/parquet-wasm) already exposes asynchronous range reads and supports the common codecs. Its README reports approximately 1.2 MB Brotli-compressed for a full reader/writer with codecs and 456 KB for a minimal uncompressed reader. These are upstream example sizes, not measured Rupam sizes or hard limits. Do not select a minimal reader by removing codecs required for supported external files. Measure the actual browser artifact and avoid pulling in a second full Arrow stack merely for a viewport. `polars-arrow` and `csveee` are conditional candidates: their exact feature closures and independent parser APIs must pass the same browser tests; otherwise select Apache's reader, a format-only crate or the shared checked scanner.

Use a separate browser release profile with measured `opt-level=3` versus size-oriented optimisation, LTO and stripped artifacts. Record raw and compressed Wasm, JS glue, workers, initial download, deferred downloads and cold instantiation latency. Measure the compiler and ingestion together, with DuckDB-Wasm reported separately until alpha.5 integration. A provisional review threshold for the data-layer bundle is 2 MB Brotli-compressed, including mandatory codecs and bindings but excluding the OCaml compiler and DuckDB. This is a budget for review, not a promise or a reason to omit required support. Load the data module only when needed if it improves startup without impairing the first open. Maintain reproducible builds and target-specific dependency audits.

### Alpha.4 browser release gates

The following are proposed additional gates. Native throughput goals remain native goals; browser performance must be compared to its own same-device range-read and decode baselines.

| Gate | Required evidence |
| --- | --- |
| Build | Locked release builds for native targets and `wasm32-unknown-unknown`, including mandatory codecs; actual wasm-bindgen packaging and wasm_of_ocaml bridge smoke test |
| Browser execution | CI runs real Chromium and Firefox; include WebKit/Safari coverage before declaring that browser supported, using a real supported browser where necessary. Test non-isolated serial mode and SIMD feature detection; threaded mode only if shipped |
| Semantics | Shared corpus yields identical snapshot digests, inferred schema, presence and exact integer facts, coverage and ordered diagnostics; floating-point results compared using the specified numerical equivalence, not an invented tolerance |
| Format coverage | CSV/TSV, every supported Parquet codec and encoding, Arrow IPC compressed and uncompressed, malformed inputs and late type promotion; identical unsupported-format behavior |
| Range I/O | Synthetic offsets crossing 2 GiB and 4 GiB, and at least one actual file larger than the chosen heap budget; no whole-file buffering; measure physical bytes and viewport amplification |
| Resource use | Establish and enforce a configurable memory budget (start testing with 256 MiB for the ingestion module and its staging buffers, excluding separately measured compiler/engine heaps); stress decompression, allocation failure, quota failure, repeated opens, worker loss and cancellation |
| Responsiveness | No long inspection loop on the UI thread; measure first preview, p95 viewport latency, startup and full inspection on declared hardware and browsers; report tail latency and bytes copied |
| Security | Audit resolved target dependencies and foreign code; test patched Zstd allocation failure and malformed frames; fuzz shared parser entry points, run browser regression fixtures, document remaining assumptions |
| Publication | No stale or partial evidence after cancellation, source changes, quota failure or worker termination; desktop and browser enforce the same lock rules |
| Footprint | Record compressed/uncompressed bundle, initialization and heap high-water; justify material regressions or exceeding the provisional budget |

The smoke test is intentionally small: open a virtual CSV and a compressed Parquet file, inspect and hash them using the Rust worker, pass the resulting observations to the actual OCaml WasmGC compiler and confirm the same requirement decisions as the desktop build; retrieve a bounded Arrow viewport. No playground UI, full SQL target or browser session implementation is required to satisfy this gate. This checks the actual integration boundary before Talon is deleted. Alpha.5 can then concentrate on the planned execution and Session services rather than replacing the file stack again.

## Verification and trust boundary

The original alpha.4 native-safety proposal explicitly requires an eventual machine-checked argument for reachable unsafe ingestion dependencies. Retaining reference Zstd, libdeflate or unsafe SIMD may conflict with that commitment. Do not silently move them outside the guarantee.

There are two defensible choices:

1. Retain the original guarantee. Use native codecs as benchmarks or transitional dependencies only; verify them, replace them, or keep the corresponding obligation open until discharged.
2. Amend the guarantee. Declare particular audited native codecs and their functional behaviour as trusted dependencies, with an explicit statement of what is no longer proved. This allows fast production implementations but weakens the eventual verification claim.

The second is proposed for evaluation because throughput is a priority. It requires author approval. A process-isolated decoder can mitigate crashes and resource abuse, but cannot independently certify that its decoded values are correct. A checksum or content hash also cannot establish decoder correctness.

Separate semantic soundness from memory safety. Prove the Rupam-owned fold and evidence rules against a reference model; establish partition independence, diagnostic precedence, bounded lengths and failure atomicity. Model the assumptions on format libraries precisely. Inventory reachable unsafe and foreign routines, audit dependencies and licenses, fuzz all untrusted entry points, and test native builds with sanitizers where applicable. Evaluate Verus for the small Rust invariants and connect their statements to the Lean semantic model. Fuzzing and differential agreement remain tests, not proofs. Track unproved obligations in the existing verification ledger. Treat wasm32 as a distinct proof/test target: pointer width, allocation failure, generated C shims, worker messaging, host imports and browser storage assumptions differ from native builds. The same functional semantics and evidence contract must hold on both. Browser sandboxing limits some effects of memory corruption but does not establish the integrity of inspection results.

## Measurement and acceptance

Freeze a baseline from the completed fast-files stack, not alpha.1 and not a historical DuckDB build. Record source revision, target, build flags and dependency lockfile. Run each candidate against identical fixtures and storage conditions. Benchmark release binaries alternately; record distributions, including median and tail latency, not only best runs.

| Dimension | Proposed acceptance gate |
| --- | --- |
| Semantics | All applicable conformance and differential tests pass on native and browser data paths; diagnostics match the specified order |
| Full CSV inspection | Preserve the baseline on representative files; aim for the existing 1 GB/s single-core and 5 GB/s warm 16-core targets where hardware permits |
| Cold inspection | Aim for at least 90% of same-file raw-read throughput on representative sequential workloads, including hashing; report exceptions and bottlenecks |
| Parquet | Preserve or improve selective inspection and fully decoded scans; report both compressed and decoded throughput |
| Viewer | No material regression in first preview or p95 viewport latency; measure bytes read, copied and decompressed |
| Memory | Bounded independent of file length, apart from explicitly budgeted metadata, maximum record size and cache artifacts; compare peak RSS |
| Binary | Compare the stripped executable and all runtime dependencies per target against the Talon baseline; provisional review threshold: +25% size needs explicit justification |
| Maintenance | Delete replaced production paths and associated format-specific logic; count code Rupam owns, including adapters and permanent patches |
| Browser portability | Satisfy the alpha.4 browser release gates above, including actual WasmGC integration, mandatory codecs and non-isolated serial operation |
| Verification | All new trust assumptions and unresolved obligations documented for both targets; no claim of full safety before the applicable proof gate is met |

The 90% and +25% thresholds are proposed review criteria, not existing project policy. They may be changed before implementation if the author chooses. A regression in a particular operation must be explained and accepted, not concealed by a faster aggregate benchmark.

Run on Linux and Windows x86-64, macOS ARM64, and the other currently supported release targets. Include a slow storage device, fast NVMe, warm cache and files larger than RAM. Use small-file latency tests; narrow numeric CSV, wide CSV, quote-heavy/multiline CSV, late type promotion and malformed final records; dictionary-heavy Parquet, high-compression pages, missing/NaN-heavy data and all supported encodings; wide IPC results and deep viewports. Include simultaneous analysis, cancellation and repeated open/close tests.

Record separate times for raw I/O, parsing, hashing, decompression, evidence, cache conversion, worker execution and display. The old reported example of 1.8 GB/s inspection against 3.48 GB/s raw reads has a physical cold-read headroom of about 1.93x; a parser benchmark cannot promise a larger improvement on that exact workload if all bytes must still be read. Larger improvements are possible through avoiding rereads, reducing decompression and reusing trustworthy cached artifacts.

## Landing order

Keep alpha.2 and alpha.3 unchanged. At alpha.4:

1. Land or pin the fast-files baseline. Create an internal data-layer interface with identical existing semantics. Add common differential fixtures and a resource/performance harness.
2. Build the shared Rust core and both adapters. Establish native linking and a browser worker smoke test with the actual OCaml WasmGC compiler. Move hashing and codecs first if independently replaceable; test both targets, including patched Zstd and allocation failure.
3. Prototype Apache Parquet with minimal features and reference Zstd. Measure full and selective inspection, then replace the current reader if the gates pass.
4. Prototype IPC readers and cache writer. Preserve specialised range reads. Replace Talon IPC or use an upstream format-only adapter where necessary.
5. Evaluate `csveee` against the fused scanner. Adopt it if the raw-input and diagnostic contracts hold; otherwise port the small scanner. Integrate the bounded native read scheduler only as needed.
6. Integrate snapshot/cache publication and verify that exported scripts retain the specified semantics. Remove superseded production code and dependencies once replacements pass the native and browser gates. Keep independent fixtures or a test-only oracle, not two production readers.
7. Run the complete portability, conformance and resource gates before removing the final Talon production paths. A replacement that passes native tests but fails browser requirements needs a portable alternative or explicit scope decision; do not defer the problem to alpha.5. Leave full DuckDB-Wasm execution, playground UI and Session integration in alpha.5.

If any full library fails, narrow the replacement to maintained format components or retain the relevant checked Talon module temporarily. Do not carry a permanent dual production stack simply to declare a migration complete.

## Suggested roadmap wording

Replace alpha.4 items 4 and 5 with the following, leaving fast results and ingestion-at-drive-speed as their subsequent integration goals:

> **Fast files.** Establish the lightweight fast-files stack (PRs 5, 14 and 15) as the semantic and performance baseline: independent inspection, lazy sources, bounded caches and rows on demand, without embedding a database engine.
>
> **A portable data layer.** One Rust core owns file inspection, decoding, compression and hashing, with bounded native I/O and a browser range-source adapter. Link it statically into the desktop build and compile it to wasm32 for the browser. Evaluate maintained Parquet, Arrow IPC and fused CSV implementations before porting format-specific code. Remove Talon's fork and superseded native paths wherever the replacements preserve semantics, selective access, memory and performance, and reduce maintenance. Require native and browser conformance, a wasm_of_ocaml bridge smoke test, bounded large-file operation and a single-threaded browser fallback before alpha.4 ships. Record the safety and functional-correctness obligations of all retained dependencies, including reference native codecs and WebAssembly shims. Establish evidence, partitioning, bounded decoding, failure and ownership invariants continuously.

For alpha.5, keep the existing browser item and amend it to reuse the alpha.4 data layer and virtual-source adapter with the DuckDB-Wasm execution worker and Session protocol. No second implementation of inspection semantics.

## Open decisions and research status

- Is the original full native memory-safety requirement non-negotiable, or may reference native codecs remain explicitly trusted? This is the most consequential policy decision.
- Can Apache Parquet meet bounded allocation and shared-read requirements with public APIs and a minimal dependency graph?
- Can either Arrow IPC implementation match Talon's viewport I/O amplification on compressed and uncompressed wide results?
- Can csveee expose all required lexical information and original buffers without a substantial fork?
- What source-stability assumption is acceptable for proof-relevant inspection of mutable external files and browser sources?
- Which Arrow and CSV candidates pass the exact browser feature, I/O, memory and size requirements? Apache Parquet has an established Wasm precedent, but the selected Rupam dependency graph remains untested.
- What browser support floor, memory budget and artifact budget should be adopted? Is shared-memory parallelism worth its deployment complexity? Default to the serial worker until measured.
- Does the planned compiler build, including any future OxCaml-specific code, remain compatible with the wasm_of_ocaml target? Test the exact compiler and Dune configurations.

This brief is an external proposal, not an approved Rupam design. The cited repository files include stacked development branches whose contents can change. The dependency APIs, selected upstream implementations, browser target documentation and Zstd advisory were examined, but no Rupam prototype was compiled, benchmarked or formally verified for this brief. The parquet-wasm precedent establishes feasibility for one upstream configuration, not compatibility of the complete proposed stack. The browser gates, bundle and memory budgets are proposed design decisions, not existing Rupam policy or measured performance. Library selection and Talon removal are conditional decisions. No speedup is claimed as measured.
