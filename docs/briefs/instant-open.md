# Ingestion at the speed of the drive

**Status:** Next on stack #17 (`talon` ← `ingestion` ← `lazy`). Land each step
on `lazy`, or on a branch stacked above it with `gh stack add`. Breaking changes
are fine (alpha); every format stays at version 1.

## Objective

Opening a file costs one pass over its bytes, at the drive's sequential speed
when the file is cold and at memory speed when it is cached. Opening it again
costs a `stat`. A binding shows its first rows before the whole file has been
read. Nothing else changes: the CSV grammar, first error in file order, and
the types inferred over the whole file (`docs/spec/tables.md`).

Read first: [lazy execution](lazy-execution.md) (what is built),
[parallel ingestion](parallel-ingestion.md) (the reader), `docs/spec/performance.md`,
`docs/spec/projects.md` (Locks), `AGENTS.md`.

## The budget

Saturating a drive is arithmetic: the drive delivers D GB/s, each core
consumes c GB/s, and the machine scales to k cores. The reader keeps up only
when k × c ≥ D, and only if the drive never waits for the CPU.

On the reference machine (i7-12700H, NVMe, Windows):
- the drive gives D = 3.48 GB/s unbuffered;
- k is about 6, the performance cores, measured on pure compute;
- c is 0.48 GB/s today, measured with `perf` in WSL on one core.

So the reader peaks near 2.4–2.9 GB/s even before I/O stalls, and measures
1.8 GB/s cold on a 24.5 GB file. Two levers close the gap: less work on the critical
path per byte, and a drive that is never idle.

| Per byte, one core | Share | Plan |
|---|---|---|
| Fused structural and classification pass (`walk_avx2`) | 67% | make it cheaper (step 4) |
| BLAKE3 | 20% | hash after the schema, on spare cores (step 1) |
| Remaining classification and census | 12% | fold into the pass |

## Steps

### 1. Hash in the same read, after the schema

The digest stays. A lock pins exact bytes with it, and the session detects
changed files with it. It moves off the path to the schema.

- Hashing a buffer from the ring (step 2) is a low-priority task. Walking the
  same buffer is high priority. The check returns, and the binding shows
  rows, as soon as every buffer has been walked. The digest follows when the
  last buffer is hashed, and `Snapshot` carries it as a value that arrives
  later. `:lock`, `rupam lock` and the reload check wait for it; nothing else
  does.
- Hash from the bytes the ring already holds, never by reading again, which
  would double the disk traffic of a cold file. A buffer returns to the ring
  only once it has been walked and hashed. Hashing therefore needs spare
  cores, not spare time. The 8 efficiency cores are spare here, since the walk
  scales to about the 6 performance cores. Give hashing its own
  pool, sized to what is left, so it never takes a walking core.
- If hashing still falls behind on a machine without spare cores, the ring
  fills and the read slows to hashing speed. Report that case as its own
  measurement; do not drop the digest.
- No spec change: the digest is the same, and it is only late. Gain: on this
  machine about 20% of the CPU per byte leaves the critical path, so c rises
  to about 0.6 GB/s and k × c to about 3.6 GB/s, the drive's speed.

### 2. A ring of reads, no barriers

Today each 64 MiB window is read, counted (quotes and newlines), then
classified, and only the next window's reads overlap the classification.

- Keep R reads of 16 MiB in flight at all times on one file handle, in a ring
  of R + 2 buffers (memory: about 100 MiB at R = 4). Measure R per platform;
  the drive reached its ceiling at 4 or more reads in flight. On Windows use
  one handle opened with `FILE_FLAG_NO_BUFFERING`, instead of `CreateFile`
  per read (`vendor/blake3/blake3_stubs.c`).
- The only state carried from one buffer to the next is the quote parity and
  the line count at its end, which come from that buffer's census.
- Each 16 MiB buffer becomes tasks as soon as it arrives:
  1. count it;
  2. once its predecessor's carry is known, split it into slices at record
     boundaries;
  3. walk the slices;
  4. release the buffer back to the ring.

  The partial record at a buffer's end is prepended to the next slice. No
  global phase waits for another.
- A buffer's results merge in file order, as now, so the first error is still
  the first in the file.
- Choose direct or buffered I/O by measurement: direct always reads at the
  drive's speed, buffered is faster only when the file is cached. Take the
  faster of the two over the first buffer, which costs about 5 ms, rather than
  today's fixed 4 GiB threshold.

### 3. Snapshots persist

- After a read, store the snapshot (schema and evidence) in the user's cache
  directory. Key it by canonical path, missing tokens, file identity and
  compiler version.
- Opening a file whose identity is unchanged then reads the stored snapshot:
  one `stat` and a small file. This holds across sessions, the language
  server and `rupam check`.
- Bound the store by entries, evicting least recently used.
- Spec: in `docs/spec/performance.md`, identity decides whether to read
  again; a lock always reads.

### 4. One core at 1 GB/s

The walk spends its time on one branch per field end, on missing-token
comparisons and on the first-byte switch. Make the common case branch-free:

- Classify in batches. The structural pass writes field end positions for a
  block of rows. A second pass then classifies one column at a time, with
  that column's state in registers. A column already settled as `String` and
  seen missing is skipped without touching its bytes.
- Missing tokens become a length and an 8-byte word mask. `""` and `NA` cost
  one compare.
- Numbers and dates use the 16-byte shape mask already written (`shape_of`);
  `number` and `date` remain only for fields longer than 16 bytes.
- Use AVX-512 masks where the CPU has them, chosen at runtime like the
  existing AVX2 path.
- Profile with `perf annotate` under `taskset -c 2` in WSL. Each change must
  keep `tabular_test.ml` agreeing with `Talon.Scan` and the regex grammar.

### 5. CSV becomes columnar once

A CSV is parsed three times: by the check, by the worker, and by the Polars
spool. Parse it once.

- The check already holds every field boundary and every column's type. In
  the same pass, write each column as Arrow IPC buffers with LZ4-frame body
  compression (`vendor/lz`), one file per input, in the snapshot store next to
  its snapshot.
- Both workers read that file instead of the CSV: Polars with `scan_ipc`, and
  R with `arrow::read_ipc_file` through the column cache in `rp_columns`. The
  spool (`rp_load`, `rp_spool`, `rp_blocks`, `rp_record_end`) and
  `session.convert_csv` are deleted. Exports keep reading the CSV.
- A value must convert exactly as the target's own reader would:
  - integers are exact;
  - decimals parse correctly rounded (Eisel-Lemire with a fallback, in
    plain C);
  - dates are days since the epoch.

  Test every type against `pyarrow.csv` on the existing fixtures and on
  generated fields.
- Cost: the write is sequential and compresses to about the CSV's size or
  less. Bound the store by bytes, as the result cache is.

### 6. Parquet in one read

- Read the file once, through the ring from step 2. The column scan decodes
  only the Float chunks whose NaN status the footer does not settle, from
  buffers the ring already holds. Today that is a second read, with one open
  per chunk.
- Zstandard is two thirds of the scan. Benchmark `vendor/lz` against
  reference zstd on the same pages, and keep whichever is faster, in plain C.
- With step 1, a Parquet file whose statistics settle every column costs only
  its footer.

### 7. First rows before the whole file

- Start the worker when the prompt appears (`Session.warm`). Send the source
  statement as soon as the schema is known; Polars import is about 1 s.
- A binding shows its first window from the first buffer, through the same
  conversion as step 5, while the full read finishes and the row count
  arrives.

## Delete

Each step removes what it makes redundant. One implementation per rule, no
copies between representations:

- **Step 1:**
  - `Blake3.feed` on bytes, and `Blake3.file`'s own reads: every digest comes
    from ring buffers;
  - `Data_file.digest`'s separate read.
- **Step 2:**
  - `Delimited`'s window and part loop, `headroom_size` and `uncached_size`;
  - `rupam_ingest_blit` and `range`, once the error locator reads Bigarrays
    directly;
  - `read_at`'s open per call.
- **Step 4:** `number` and `date` for short fields.
- **Step 5:**
  - the Polars spool and its tests;
  - `session.convert_csv`;
  - the CSV branches of `rp_read` and `rp_load` in sessions;
  - `rp_quoted`.
- **Step 6:**
  - `Parquet_source.columns`' separate read and per-chunk opens;
  - `Data_file.read`'s Parquet branch, folded into the ring.
- **Always:**
  - `Talon.Scan` entry points nothing calls (`reuse`, `pos`, `len`,
    `quoted`);
  - `test/oracle` benchmarks of removed paths.

## Measuring

- Release builds. Run the old and new binaries alternately, 15 runs each, and
  report the minimum and the median. Measure on an idle machine; the figures
  in [lazy execution](lazy-execution.md) were taken under load.
- **Cold:** `C:\rupam-bench\trips24.csv` (24.5 GB) against an unbuffered raw
  read of the same file.
- **Warm:** `trips.csv` (1.1 GB) and `examples/large/trips.parquet` (508 MB),
  against a buffered raw read.
- **One core:** `taskset -c 2` in WSL, which also limits the domain count.
- **End to end:** pipe a bind into `rupam repl`, and record the time to first
  rows, the time to the row count, the worker's peak memory, and the store's
  size.
- Keep a step only if it measures faster, and put before and after in its
  commit message.

## Done

- A cold read runs at 90% or more of the drive's unbuffered sequential speed
  on Windows, Linux and macOS.
- A warm check runs at 5 GB/s or more, and one core at 1 GB/s or more.
- Reopening an unchanged file takes under 5 ms.
- First rows of a 24.5 GB CSV appear in under 1 s.
- Every suite is green, with these tests added:
  - snapshots replaced at the same size and deleted and recreated;
  - ring boundaries forced at every awkward byte;
  - columnar values against `pyarrow.csv`;
  - first rows against the whole read.
