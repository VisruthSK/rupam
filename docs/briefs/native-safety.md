# A memory-safe native layer for Rupam

**Status:** Proposed; part of `0.0.0-alpha.4`, after fast files.

*Design proposal based on the Talon, ingestion and lazy branches, 2 December 2026.*

## Objective

Rupam should provide extremely fast, portable data inspection and ingestion without depending on unverified memory-unsafe application code. The compiler should remain small, easy to distribute and maintainable by a small team. Wherever possible, achieve this by composing existing libraries rather than writing or maintaining low-level infrastructure.

This is particularly important for Rupam because ingestion establishes the facts on which the compiler relies. An incorrect decoder, schema inference routine or snapshot digest can invalidate an otherwise sound analysis. The native layer must therefore be considered part of the compiler's correctness story.

## Design requirements

- Memory safety by default. Use checked OCaml and safe Rust for application code. Eliminate handwritten C, unchecked indexing, unsafe casts and raw-pointer manipulation wherever possible. Any remaining unsafe application dependency or foreign-function operation should have a machine-checked safety argument before the layer is described as fully memory-safe. The compiler toolchains, their runtimes, standard-library primitives, operating system and external analytical engines are explicit trust assumptions; third-party ingestion libraries are not exempt merely because Rupam did not write them.
- Correctness and verifiability. Prefer libraries and algorithms whose safety and functional correctness can be established independently. Prove the properties that matter to Rupam, especially the soundness of inferred evidence and its relationship to the actual snapshot. Do not treat successful differential tests, fuzzing or an absence of `unsafe` in a wrapper as proofs.
- Exceptional general-purpose performance. Preserve streaming, bounded working memory, parallelism, efficient SIMD dispatch and the avoidance of unnecessary allocations and copies. Optimise across varied datasets, storage devices, core counts and CPU architectures. Avoid special cases or fixed tuning parameters justified only by a particular benchmark.
- Minimal implementation and maintenance. Prefer existing, well-maintained dependencies with narrow interfaces and small transitive closures. Maintain only the functionality specific to Rupam. Avoid permanent forks unless they buy a concrete safety, correctness or performance improvement that cannot reasonably be obtained upstream.
- Portability and distribution. Keep the existing native support for Windows, Linux and macOS, and preserve a path to ARM64 and the browser. The solution must coexist with the planned use of OxCaml and erasure to standard OCaml. Native releases should remain compact, self-contained executables without additional user-installed runtimes or toolchains.

## Proposed direction

Keep OCaml and Talon as the foundation. Introduce a small Rust library for the operations currently requiring native extensions, and link it statically into the native Rupam build. Keep the compiler, Session, evidence model, file-format readers and analytical semantics in OCaml wherever they do not benefit from moving.

The [Talon migration](https://github.com/VisruthSK/rupam/pull/5) already eliminates the need to embed a database engine. Preserve that decision. The [ingestion changes](https://github.com/VisruthSK/rupam/pull/14) also establish a useful design: combine structural validation and type inference over input slices, with overlapped reading and hashing. The [lazy evaluation changes](https://github.com/VisruthSK/rupam/pull/15) reinforce the need to avoid eagerly materialising entire tables. A replacement must retain these properties rather than simply substitute a conventional CSV or dataframe API.

The first migration should remove native code, not enlarge the scope of the ingestion subsystem. In particular, retain the existing Arrow IPC and Parquet readers and replace their compression dependencies. Replace the custom BLAKE3 bindings and CSV kernels with narrowly scoped Rust functions. Remove Talon's unchecked OCaml accesses independently of the Rust work.

### Dependencies to evaluate

| Operation | Preferred starting point | Considerations |
| --- | --- | --- |
| SIMD and CPU dispatch | [`fearless_simd`](https://docs.rs/fearless_simd/latest/fearless_simd/); alternatively [`pulp`](https://docs.rs/pulp/latest/pulp/) | Use checked vector loads, comparisons, masks and runtime dispatch. Both the performance and the safety of the selected internal primitives need examination. |
| Byte search | Standard Rust or [`memchr`](https://docs.rs/memchr/latest/memchr/) | Use only where it complements the fused SIMD scanner rather than repeating its work. Audit selected accelerated paths. |
| UTF-8 validation | Standard Rust; evaluate [`simdutf8`](https://docs.rs/simdutf8/latest/simdutf8/) for non-ASCII input | Implements the Keiser-Lemire lookup algorithm and provides fast validation and detailed error APIs. Its internal unsafe SIMD paths require verification or checked replacements. |
| Decimal-to-binary floating-point conversion | Rust's standard `str::parse::<f64>()`; evaluate [`fast-float2`](https://docs.rs/fast-float2/latest/fast_float2/) for direct byte-slice conversion | The standard library already implements Eisel-Lemire. Convert only when a numeric value is required; retain Rupam's separate lexical classification. Prefer the standard library unless a dedicated crate offers a demonstrated benefit. |
| Snapshot hashing | [Official `blake3` crate](https://docs.rs/blake3/latest/blake3/) | Reuse the streaming and parallel APIs; retain the existing digest format. Select and inspect the actual Rust/native implementation and features. Pure Rust does not imply unsafe-free SIMD. |
| Parquet LZ4_RAW | [`lz4_flex`](https://docs.rs/lz4_flex/latest/lz4_flex/) | Use the checked block decoder with caller-provided output storage; avoid enabling unchecked decoding. |
| Parquet Gzip | [`flate2`](https://docs.rs/flate2/latest/flate2/) with explicit `miniz_oxide` backend | Reuse Gzip framing and checksum handling. Do not implement a new wrapper around raw Deflate or allow Cargo feature unification to select an unintended backend. |
| Parquet Snappy | [`snap`](https://docs.rs/snap/latest/snap/raw/struct.Decoder.html) | Its raw decoder accepts a caller-provided output buffer. [The implementation](https://docs.rs/snap/latest/src/snap/decompress.rs.html) contains unchecked copies; evaluate checked replacements or verification of these routines. |
| Parquet Zstandard | [`ruzstd`](https://docs.rs/ruzstd/latest/ruzstd/); evaluate [`decode_zstd`](https://docs.rs/decode-zstd/latest/decode_zstd/) | The latter advertises a dependency-free safe decoder but has format limitations and limited maturity. Select only after auditing compatibility, resource limits, safety and performance. |
| File I/O and parallelism | Rust standard library; Rayon or a narrow aligned-I/O abstraction if needed | Preserve efficient reads and buffer reuse. Direct I/O alignment, short reads, tails and platform-specific requirements must remain explicit. |
| OCaml interoperability | Thin hand-written glue over a plain C ABI; [Dune foreign archives](https://dune.readthedocs.io/en/stable/reference/foreign-archives.html) | Existing static-linking machinery is preferable to a new binding framework. [`ocaml-rs`](https://zshipko.github.io/ocaml-rs/) is a fallback only: about 1M downloads, 4 reverse dependencies, one maintainer, and unsafe internals that would join the trusted base. The glue still requires a safety argument. |

These are starting points, not a proposed mandatory dependency closure. Select one SIMD abstraction, one implementation per required codec and the smallest useful set of supporting libraries. The ideal outcome is less low-level code to maintain than today, even after accounting for bindings and build integration.

### CSV inference and I/O

Rupam's CSV grammar and evidence semantics are specialised enough to justify a small amount of custom code. Use library primitives for vector operations, byte scanning and validation, while expressing the actual classification and inference rules in checked code. Avoid adopting a generic parser whose accepted inputs or interpretation of missing values, numbers, quoting or record boundaries differ from Rupam's specification. Preserve the existing diagnostic behaviour and the distinction between a fast successful scan and a more detailed error path.

#### Reuse established parsing algorithms

Daniel Lemire's research offers several useful primitives for this layer. The relevant question is which operations can be delegated to existing implementations without changing Rupam's grammar, introducing extra passes over the data or enlarging the trusted code unnecessarily.

**Structural scanning.** The existing [`tabular_stubs.c`](https://github.com/VisruthSK/rupam/blob/ingestion/lib/native/tabular_stubs.c) already uses SIMD character masks and prefix XOR to identify quoted regions, an approach closely related to Langdale and Lemire's [*Parsing Gigabytes of JSON per Second*](https://arxiv.org/abs/1902.08318) (2019). Preserve this algorithm in the Rust port, expressing the vector operations through a checked SIMD abstraction. Its proof should account for CSV's doubled quotes, record boundaries, CRLF, arbitrary chunk boundaries and malformed records. The JSON algorithm is a useful reference for structural scanning, but a JSON parser is not a suitable CSV dependency.

**UTF-8.** [Keiser and Lemire's lookup algorithm](https://arxiv.org/abs/2010.03090) (2021) is available through `simdutf8`, a Rust derivative of the validation implementation in simdjson. It is a particularly natural replacement for the custom `utf_8` routine in `tabular_stubs.c`. Preserve the existing ASCII fast path and consider the library's `basic` API for bulk validation of complete slices, with its `compat` API or the checked reference scanner for locating errors. If validation spans arbitrary chunks, preserve incomplete UTF-8 sequences across boundaries or use a suitable streaming interface. Do not validate the same bytes again when an earlier operation has already established their validity. Verify the enabled architecture-specific implementations; the paper establishes an algorithm, not the memory safety of every port.

**Numeric conversion.** [Lemire's *Number Parsing at a Gigabyte per Second*](https://arxiv.org/abs/2101.11408) (2021) describes fast, correctly rounded decimal conversion. Rust's [standard-library implementation](https://doc.rust-lang.org/src/core/num/imp/dec2flt/lemire.rs.html) already uses Eisel-Lemire as part of its floating-point parser, so Rupam can reuse this work without a new dependency. The current CSV inference pass classifies fields by lexical shape, integer range and special tokens; it does not generally convert decimals to binary floating-point numbers. Retain that distinction. Use a numeric conversion library when fetching values or collecting evidence that genuinely requires them, subject to Rupam's own lexical grammar, integer limits, NaN, infinity, overflow and underflow policies. Do not infer a type merely because a generic numeric parser accepts its spelling.

If byte-oriented conversion proves worthwhile, `fast-float2` supports full and partial parsing directly from byte slices. Prefer full-field parsing, with lexical validation where required. The original `fast-float` crate has an [unresolved soundness advisory](https://rustsec.org/advisories/RUSTSEC-2024-0379.html); `fast-float2` also had a [bounds-checking defect](https://rustsec.org/advisories/RUSTSEC-2025-0002.html), fixed in 0.2.2. Use a patched, audited version if adopting it, and require the same safety argument as for any other application dependency. There is no reason to fork a numeric parser unless the standard implementation and suitable upstream alternatives fail to satisfy a concrete requirement.

Other work related to Lemire's research, such as [Roaring bitmaps](https://docs.rs/roaring/latest/roaring/), [SIMD integer packing](https://docs.rs/bitpacking/latest/bitpacking/) and [binary fuse filters](https://docs.rs/xorf/latest/xorf/), may eventually be useful for compact row selections, cached indexes or membership queries. Keep these outside the native migration until an actual need emerges. Probabilistic filters must not independently certify exact evidence, and specialised bit-packing formats must not be presumed compatible with Parquet encodings. Likewise, defer [`simd-json`](https://docs.rs/simd-json/latest/simd_json/) until JSON support warrants it. These Rust libraries are implementations or derivatives of related research, not necessarily authored by Lemire himself.

#### Streaming and resource management

Retain a bounded streaming pipeline in which the buffers used for inspection are also used for snapshot hashing. Prefer a simple buffered path first, then use aligned and parallel direct reads where they offer a general benefit. Direct I/O should be an implementation choice, not part of the data semantics. A successful scan must establish evidence for the exact bytes hashed; concurrent changes to the source must not produce a lock that falsely certifies a coherent snapshot.

For compressed input, validate lengths before allocation, enforce resource budgets and require the actual decompressed size to agree with validated metadata. Handle unsupported formats explicitly rather than silently producing partial or misleading evidence.

### The foreign-function boundary

Rust does not make an OCaml foreign call safe by itself. The interface should consist of a small number of coarse operations over files, bounded byte buffers or pages. Avoid crossing the language boundary per row or cell. Prefer Rust-owned buffers and compact returned evidence for file inspection; share large buffers only when their ownership, lifetime and aliasing rules can be established.

Separate the Rust computation crate (with `#![forbid(unsafe_code)]`) from the binding code. Ensure that OCaml values remain rooted when required, runtime locks and domains are handled correctly, Rust panics cannot unwind through the ABI, and memory is released by its owning allocator. Avoid taking references to memory that another domain can mutate. Keep the glue as thin as the interface allows. It exchanges only integers, pointers, lengths, Bigarrays and opaque handles, with a few dozen lines that can be read in full. OCaml wraps it with checked constructors, and `ocaml-rs` is a fallback only if the glue grows beyond that.

Rules for every foreign call:

- Catch panics at each entry point (`catch_unwind`) and return an error variant. Do not build with `panic=abort`: a decoder bug must not kill the session.
- Rust never calls back into OCaml and never raises an OCaml exception. Cancellation is a Rust-owned atomic flag that OCaml sets and Rust polls; progress is returned data; OCaml raises from the returned variant.
- Nothing on the OCaml heap is referenced across a call. Pass copied small inputs, or the pointer and length of a Bigarray, which lives outside the heap and is kept alive for the whole call.
- Release the runtime lock around long computations so Rust can run its own thread pool, which makes the previous rule mandatory. Rust threads never touch the OCaml runtime.
- A Rust-owned resource is an opaque custom block with an explicit `close` as the normal path and a finaliser as the fallback. Each side frees only what it allocated.

Build a single Rust static archive for native releases and link it through Dune. The build should use the ABI and linker compatible with the OCaml toolchain, particularly on Windows. Rust and Cargo are build-time dependencies only. Erasure applies to the OCaml source; the Rust archive is compiled separately for each target. Native interoperability and the browser must have separate adapters, since `wasm_of_ocaml` uses WasmGC rather than the linear-memory representation of conventional Rust Wasm. The computation library should remain independent of both adapters.

## Dependency and verification policy

Pin the resolved Cargo closure and enabled features. Use [`cargo vendor`](https://doc.rust-lang.org/cargo/commands/cargo-vendor.html) where local, reproducible source availability is desirable. Keep unchanged dependencies identical to upstream; use explicit patches or focused forks when necessary. Vendoring alone provides no safety guarantee and must not prevent security updates.

Audit the code actually reachable in each release configuration, including platform-specific SIMD paths, build-selected C or assembly, unsafe Rust internals and binding dependencies. A safe public API is useful, but it does not prove the soundness of its implementation. Prefer checked implementations; if an unchecked operation is necessary, isolate it and establish its safety rather than simply documenting the assumed invariant. Retain an explicit inventory of unresolved unsafe dependencies until they are eliminated or verified.

For functional verification, start with the small properties whose failure would invalidate compiler evidence:

- Accelerated CSV inspection agrees with an independent checked reference for every supported input, including rejected inputs. The inferred types, missingness and other reported facts are sound under Rupam's grammar. UTF-8 validation agrees with the checked reference on valid and invalid sequences. Where numeric conversion supplies evidence, establish agreement with the specified rounding, range and special-value semantics independently of lexical classification.
- Processing the same bytes in different partitions, or with different worker counts and SIMD implementations, produces the same result. Boundary conditions and first-error ordering are preserved.
- Decoding respects input and output bounds, validates lengths and arithmetic, and correctly implements supported encodings. Hashing agrees with the existing BLAKE3 snapshot identity and official vectors.
- A failed, interrupted or inconsistent inspection cannot publish successful evidence or a valid lock.

Use [Verus](https://verus-lang.github.io/verus/guide/) or another appropriate deductive verifier for Rust functions and state transitions where practical; [Kani](https://model-checking.github.io/kani/) is useful for bounded kernels and finite-state cases. Keep proof assumptions explicit, especially calls into external libraries, SIMD intrinsics and the OCaml runtime. Bounded checks and trusted function specifications must not be presented as unrestricted proofs of the implementation.

Retain the current conformance and differential tests. Extend them with malformed-input fuzzing, cross-target testing, resource-exhaustion tests and varied performance workloads. Test against independent readers where semantics coincide and against Rupam's own specification where they differ.

## Implementation decision

Prototype the dependency-backed approach incrementally. Begin with the compression and hashing substitutions, which have relatively clear interfaces. Evaluate replacing the custom UTF-8 validator and then port the existing fused CSV algorithm to checked SIMD-backed code where necessary. Use standard-library numeric conversion first; add a dedicated byte parser only if the value-decoding path warrants it. Evaluate each substitution in the actual ingestion pipeline; retain the existing implementation as a comparison until its replacement has demonstrated semantic equivalence and satisfactory performance.

A hard fork is justified if it removes a material unsafe dependency or enables a verifiable implementation with otherwise unavailable performance. It is not the default. If a safe upstream crate satisfies the requirements, use it unchanged. If a small checked patch is sufficient, prefer that over inheriting a new library's entire maintenance burden.

Do not commit to a Rust migration merely for the sake of replacing C. If checked OCaml, a verified existing native implementation or an already available dependency is simpler and meets the same requirements, use it. The goal is to remove unverified memory-unsafe application code while keeping Rupam fast, portable and small, with the least infrastructure of its own.

## Status and open questions

This is a proposed direction, not a completed safety audit. The branch descriptions, selected implementation files and upstream documentation support the architectural feasibility; they do not establish performance parity or a fully memory-safe dependency closure. The principal unresolved points are safe Zstandard decoding, verification of the chosen SIMD, UTF-8 and BLAKE3 implementations, the FFI safety argument, and portable aligned I/O. Resolve these through targeted experiments and audits before adopting the final dependency set.

Repository context: [Talon native build](https://github.com/VisruthSK/rupam/blob/talon/lib/native/dune), [Talon scanner](https://github.com/VisruthSK/rupam/blob/talon/vendor/talon/scan.ml), [BLAKE3 stubs](https://github.com/VisruthSK/rupam/blob/talon/vendor/blake3/blake3_stubs.c), [CSV native kernels](https://github.com/VisruthSK/rupam/blob/ingestion/lib/native/tabular_stubs.c). Platform context: [OxCaml support](https://oxcaml.org/get-oxcaml/), [OCaml WebAssembly compilation](https://ocaml.org/tools/wasm-target), [Rust Windows ABIs](https://rust-lang.github.io/rustup/installation/windows.html).
