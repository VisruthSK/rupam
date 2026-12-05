# Parallel one-pass ingestion

**Status:** Windowed parallel reader built on `talon`; per-core structural index next.

## Objective

Reading an input for checking or locking costs what the hardware costs. One
read of each byte produces its BLAKE3 digest, its schema and the evidence its
obligations demand, using every core.

| Input | Target |
|---|---|
| Small files (KB to a few MB) | the cost of opening and reading the file: tens of microseconds, no domain or pool start-up on the path |
| Files in the page cache | at least 5 GB/s for the full read (digest, schema and evidence) on 16 cores; at least 1 GB/s on one core |
| Cold files | the storage's sequential throughput (3.48 GB/s on the reference NVMe) |
| Files larger than memory | the same throughput, in bounded memory |

Throughput is reported against a raw read of the same file on the same
machine, cold and warm (`docs/spec/performance.md`). Semantics do not change:
the grammar, types, first-error-in-file-order diagnostics and line numbers in
`docs/spec/tables.md` stay exactly as they are.

Read first: `docs/spec/tables.md`, `docs/spec/projects.md` (Locks),
`docs/spec/performance.md`, `AGENTS.md`, and Ellmann and Neumann, *One Pass to
Parse Them All: Fused Parallel CSV Processing*, PVLDB 19(11), 2026.

## Where it stands

Steps 1 to 6 below are built (`Delimited.read`): 64 MiB windows read with
aligned native reads, a parallel census of quotes and newlines per 1 MiB
slice, exact quote state and line per slice from the prefix, slices tokenized
and classified on the pool with one reused scanner per domain, the next
window read during that pass, BLAKE3 subtrees hashed in parallel per window,
and results merged in file order. One code path serves every file size.

Measured on `trips.csv` (1.115 GB, 6 columns, no quotes), WSL on an
i7-12700H, alternating old and new binaries while another session loaded the
machine (load average 5 to 7): the full read (digest and schema) went from
7.0 s to 4.05 s at best. A quiet-machine measurement and the 24.5 GB native
Windows run are still to do.

What the profiles showed, in order:

- Reading 64 KiB at a time and parsing between reads serialised I/O and
  parsing: 8 MiB reads alone run at 1.65 GB/s against 0.83 GB/s, so windows
  read with large native reads and overlap the parse.
- A systhread read-ahead made things slower (24.5 GB: 181 s to 212 s):
  systhreads share one domain's runtime lock and the tokenizer holds it.
  Overlap I/O with tasks on the pool, not threads.
- Allocating a fresh buffer per batch caused 1,251 major collections per file,
  each synchronising every domain. The scanner now compacts in place and each
  domain reuses one scanner: 9 major collections.
- This machine's parallel ceiling is about 6x, not 16x (6 performance cores
  with two threads, 8 efficiency cores), measured with pure compute on N
  domains. Report scaling against that ceiling.
- The tokenizer core (`Talon.Scan.record`) is now half the CPU time, walking
  every byte with branches. The per-core structural index below is the next
  step, and the only way to clear 1 GB/s per core.

Measure with alternating binaries and minimums; wall time on a shared laptop
varies 2x between runs, and WSL exposes no hardware counters.

## Design

Ingestion is a fold over fixed-size slices with a mergeable accumulator, the
model in the paper: `init`, `accumulate` and `merge`, merged in file order.
Our accumulator is what inference already keeps per column (candidate types,
presence, NaN, first infinity, first error); the lock evidence (counts,
bounds) joins it.

1. **Windows.** Read the file in windows of 64–256 MiB with direct I/O into
   aligned buffers, the reader `Blake3.file` already uses at 2.9–3.4 GB/s,
   two windows in flight so reading overlaps work. Memory stays bounded for
   any file size. Small files take one buffered read and the sequential path.
2. **Slices.** Split each window into 1 MiB slices, handed to a persistent,
   session-owned domain pool through an atomic counter (no per-call pool
   start-up). Each slice is touched by one domain while it is in cache.
3. **Hash and count, per slice.** In one pass over the slice: hash its BLAKE3
   chunks (16 MiB subtrees span 16 slices; merge chaining values in order as
   `Blake3.file` does), count quotes, and count newlines.
4. **Exact boundaries.** Our grammar rejects a quote inside an unquoted field
   and escapes a quote by doubling it, so in every accepted file the quote
   count's parity gives the exact inside-quotes state at each slice start;
   a prefix over slices also gives each slice's first line number. No
   speculation and no retries. A malformed file is still reported correctly:
   every slice before the first malformation is well formed, so its state is
   exact and the first error in file order is found where the sequential
   reader finds it.
5. **Tokenize and classify, per slice.** From its first record boundary to
   the next slice's, build the structural index with SIMD and fold records
   into the slice's accumulator. A record crossing a window edge is carried to
   the next window.
6. **Merge** accumulators in slice order: AND the type candidates, OR
   presence and NaN, keep the earliest infinity and the earliest error with
   its line, and finish the BLAKE3 tree.

### Per-core speed

The parallel structure only multiplies per-core speed; each core must reach at
least 1 GB/s so that 16 cores clear 5 GB/s with room for imperfect scaling.
5 GB/s on one core is not a target: the paper's tuned SIMD parser reaches
1.8–2.1 GB/s single-threaded while only counting records.

- **Structural index in C** (the [native safety brief](native-safety.md)
  proposes porting this algorithm to checked, SIMD-backed Rust and replacing
  the C kernels, subject to measured parity), beside the BLAKE3 kernels and chosen at runtime
  the same way (AVX2, AVX-512, NEON, scalar fallback): 64-byte vectors,
  bitmasks for separator, newline, carriage return and quote, the in-quotes
  mask by prefix XOR (carry-less multiply: `pclmulqdq`, `vmull_p64`), field
  begin and end positions extracted from the masks. The paper's core costs
  about 1 cycle per byte. Field counts are checked against the header's.
- **UTF-8 validation** vectorized per slice, as in simdjson; nearly free.
- **Classification** without per-field calls or allocation: an 8-byte
  digit test, fixed-width date checks, skip a column entirely once it can only
  be `String`, and fold counts and bounds as integers.
- No C++; plain C only, as for BLAKE3 and the lz codecs, unless the native
  safety brief's replacement lands first.

### Dependencies to evaluate before writing kernels

Prefer a small, statically linked, maintained C library to custom unsafe
code, if it fits the semantics. Evaluate in this order, with a benchmark and
the DuckDB differential before adopting anything:

- **zsv** (C, MIT): SIMD CSV tokenizer with bounded memory and WebAssembly
  support. Check that it exposes a low-level, per-range tokenizer we can drive
  from our own slices, reports exact byte offsets for our diagnostics, and
  accepts exactly our grammar (and rejects what we reject). Note: Ellmann and
  Neumann excluded zsv 1.3.0 from their evaluation because its parallel mode
  miscounted records on quoted input (26,834 rows for a 3,000-row file whose
  sequential count was right), so use only its sequential tokenizer on our
  exact slices, if at all.
- **SIMDe** (header-only C, MIT): portable SIMD intrinsics for x86, ARM and
  WebAssembly. The likely base for our own structural scanner if zsv does not
  fit: one implementation instead of one per architecture.
- **ocaml_intrinsics_kernel** is already in the lock: popcount and
  count-trailing-zeros from OCaml for bitmask walking without a C call.
- **Not simdutf**: its C interface wraps C++, and the option to drop the C++
  standard library is experimental and unavailable under Visual Studio. Write
  vectorized UTF-8 validation on SIMDe instead, after simdjson's algorithm.
- **Not ocaml_simd**: it needs OxCaml.

### Parquet

Footer statistics settle what they can. Otherwise the same windowed reader
hashes the file and the pool decodes only the column chunks evidence still
needs, from the bytes already read.

## Verification

- The tokenizer agrees with DuckDB field for field, with slice and window
  boundaries forced at every awkward position: inside a quoted field, between
  `\r` and `\n`, between the two quotes of `""`, inside a multi-byte UTF-8
  character, and at a BOM.
- The parallel result equals the sequential result (types, nullability,
  counts, bounds, digest, first error and its line) on every fixture and on
  generated files, property-tested.
- The digest equals `Blake3.file` on the same bytes.
- `scripts/dev check`, the Windows-native suite and CI on every release
  platform.

## Measurement

For each of a KB file, `trips.csv` (1.1 GB) and a 24 GB file, cold and warm,
natively on Windows, Linux and macOS: raw read, digest only, the full read
(digest, schema, evidence), and DuckDB's whole-file inference and parallel
load, alternating in one session. Report GB/s and the fraction of the raw read
for each. First explain why the Windows-native reader is about 4x slower than
WSL on the same code.
