# Ingestion at the speed of the drive

**Status:** The next work on stack #17 (`talon` ← `ingestion` ← `lazy`). Land
each item on `lazy`, or on a branch stacked above it with `gh stack add`.

## Objective

Opening a file in Rupam costs what reading it costs. A check, schema, digest
and evidence come from one read of each byte, at the drive's sequential speed
when the file is cold and at memory speed when it is cached, on every release
platform. Binding and inspecting a result never waits for more than the
rows shown. Reopening an unchanged file costs a `stat`.

Semantics do not change. That covers:
- the CSV grammar and the first error in file order (`docs/spec/tables.md`);
- one checker;
- locks that read the bytes;
- results identical to a whole read.

Read first: [lazy execution](lazy-execution.md) (what is built and measured),
[parallel ingestion](parallel-ingestion.md) (design of the reader),
`docs/spec/performance.md` (Throughput), `AGENTS.md`.

## Targets

| Case | Target | Now (i7-12700H, NVMe, native Windows) |
|---|---|---|
| Cold file, any size | the drive's sequential read: 3.48 GB/s unbuffered here | 1.8 GB/s on 24.5 GB (13.6 s) |
| Cached file | 5 GB/s or more for the full check | 2.1 GB/s Windows, 2.4 GB/s WSL (`trips.csv`, 1.1 GB) |
| One core | 1 GB/s | 0.48 GB/s (WSL, `taskset`) |
| Parquet check, 508 MB | footer plus the drive read of the chunks evidence needs | 0.52–0.67 s |
| Reopen an unchanged file | one `stat` | a full read |
| Bind to first result | the larger of the check and worker start | about their sum (1.3–1.5 s for the Parquet file) |
| Memory | bounded, independent of file size | 175 MB on 24.5 GB |

Saturation is the main goal. To keep a 3.5 GB/s drive busy, the CPU must
consume bytes faster than they arrive on the cores this machine actually
scales to. That is about 6x, not 16x: 6 performance cores, measured on pure
compute. So:
- a core must do the whole per-byte job at 0.6 GB/s or more;
- reads must stay queued far enough ahead that the drive never idles.

## Where the time goes

Measured with `perf` in WSL on one core, checking `trips.csv`:
- `walk_avx2`, the fused structural and classification pass: 67%;
- BLAKE3: 20%;
- the remaining number and date classification: 7%;
- the census: 5%.

On cold files the pipeline is serial at window granularity:
1. read a 64 MiB window in four 16 MiB parts;
2. count quotes and newlines (the census);
3. classify the slices, while the next window's reads run alongside.

Only two windows are ever in flight, and the census and classification phases
each end with a barrier.

## Work, in order of value

### 1. Saturate cold reads

- **Deeper queue.** Keep 4 to 8 windows in flight (bounded memory: depth ×
  64 MiB). Issue reads in 2 to 4 MiB units, sized to the drive's best queue
  depth, and measure that depth on Windows, Linux and macOS. On Windows,
  use overlapped `ReadFile` on one handle opened with
  `FILE_FLAG_NO_BUFFERING | FILE_FLAG_OVERLAPPED`, rather than a pool thread
  blocking per part and a fresh `CreateFile` per read (`blake3_stubs.c`
  `read_at`). On Linux, measure `io_uring` against `pread` on the pool; on
  macOS, `F_NOCACHE` with `pread`.
- **No barriers.** Turn the per-window phases into a pipeline. Census, hash
  and classification of window *n* run while window *n+1* is read and window
  *n+2* is queued. Slices start as soon as their census prefix is known.
- **Direct I/O by measurement, not size.** Today files of 4 GiB or more
  bypass the page cache. Decide per file from what the read costs: buffered
  when the file is likely cached (it was written or read recently, or it is
  small), direct otherwise. Record both paths' speed in the brief.
- **Hash off the critical path.** BLAKE3 is a fifth of CPU per byte. Make sure
  it uses AVX-512 where present (the runtime dispatch exists), runs on the
  same cache-hot slice as the walk, and never serialises on the last
  partial span.
- Measure each change cold (`trips24.csv`, after a reboot or with direct I/O)
  and warm, against a raw read of the same file.

### 2. One core at 1 GB/s

The fused C pass is 67% of single-core time.
- Profile with `perf annotate` (WSL, `taskset -c 2`).
- Likely costs:
  - a mispredicted branch per field end;
  - the missing-token comparison on every short field;
  - the `classify` switch on the first byte.
- Remedies:
  - Classify fields in batches of positions rather than one at a time.
  - Skip every column already settled as `String` and seen missing. The
    check is cheap, but it is still made per field.
  - Compare missing tokens by length and first 8 bytes in one word.
  - Use AVX-512 masks where available.
- Keep the property tests: any rule change must agree with `Talon.Scan` and
  the regex statement of the grammar in `tabular_test.ml`.

### 3. Remember snapshots across sessions

- Persist each snapshot (digest, schema, evidence) in the user's cache
  directory. Key it by path, missing tokens, file identity (size, times,
  inode or Windows file id) and compiler version.
- Reopening an unchanged file is then one `stat`. Identity only decides
  whether to read again; `:lock` and `rupam compile` read the bytes.
- Bound the cache by entries, and state the rule in
  `docs/spec/performance.md`.

### 4. Parquet in one read

- Hash and scan from the same windows: the column scan decodes the Float
  chunks the evidence needs from bytes the digest already read.
- Open the file once per group of chunks, not once per chunk (about 1,700
  opens for the 508 MB file). This was tried and reverted unmeasured.
- Zstandard decoding is two thirds of the scan. Benchmark the `lz` decoder
  against reference zstd on the same pages; keep plain C.
- Use footer statistics wherever they settle a column.

### 5. Start the worker during the check

Start the worker when the prompt appears (`Session.warm`), and send the source
statement as soon as the checker has the schema, so a bind costs the larger of
the two. Polars import is about 1 s of the first bind.

### 6. Spool from the native read

The Polars spool parses a large CSV a second time in PyArrow (3.7 s for
1.1 GB). Instead, write Parquet parts during the checking read, which already
has every field boundary and type, and give the worker their paths. Exports
keep `rp_read`.

### 7. Results

- Show the first window from the snapshot while the row count is computed.
- Make deep pages of a filter or sort constant with index views
  ([results](result-architecture.md), part 3).
- Profile the dplyr many-group summary that ran for minutes
  ([lazy execution](lazy-execution.md), Not built).

## Delete

After each item lands, remove what it makes redundant:

- `Talon.Scan` is used only to locate errors. Remove what nothing calls:
  - `reuse`, `pos`, `len` and `quoted`;
  - batch handling that only the old classification path needed.
- `rupam_ingest_blit` exists only for `range` feeding the error-locating
  tokenizer. Fold the tokenizer onto Bigarrays and drop the copy.
- The `uncached_size` threshold, once direct I/O is chosen by measurement.
- `Blake3.feed` (bytes) and `Blake3.file`, once every caller reads through
  the windowed reader; keep one hashing path.
- `Data_file.digest`, once `lib/native/lock.ml` and `bin/rupam_cli.ml` take
  digests from snapshots.
- `Parquet_source.columns` and `Data_file.read`'s separate Parquet branch,
  once item 4 gives one read.
- The sequential CSV paths in `vendor/talon/scan.ml` that no test or caller
  exercises.
- The OCaml duplicates of rules that moved to C (`classify`, `number`, `date`
  and the like), if any remain.
- Every benchmark in `test/oracle` that measures a removed path.

The rule: one implementation of each grammar and evidence rule, no dead
entry points, and no copies between representations that a Bigarray view
avoids. Deletions keep every suite green, and a deletion that changes a
measured number reports it.

## How to measure

- Release builds. Run `rupam check FILE.rp` with the old and new binaries
  alternating, 15 times each, and report the minimum and median. The machine
  is rarely idle, so single runs mislead: the Parquet check read 1 s under
  load and 0.55 s quiet.
- Cold: `C:\rupam-bench\trips24.csv` (24.5 GB) with direct I/O on, against
  `dd` or an unbuffered raw read of the same file.
- Warm: `C:\rupam-bench\trips.csv` (1.1 GB) and
  `examples/large/trips.parquet` (508 MB), against a buffered raw read.
- One core: WSL with `taskset -c 2`, which also limits the domain count.
- End to end: pipe a bind through `rupam repl`, and record wall time, the
  worker's peak memory and its temporary folder's size.
- Keep a change only if the measurement improves, and put before and after in
  the commit message.

## Verification

- `test/unit/tabular_test.ml`, `ingest_test.ml`, `test/windows`, `cache.py`
  and `cache.R`.
- The DuckDB and pyarrow differentials, and BLAKE3 against the official
  vectors.
- Windows, window and part boundaries forced at every awkward position.
- A persisted snapshot replaced with the same size and a different time, and
  one deleted and recreated.
- Every Linux suite, and the native Windows `test/windows`, before pushing.
