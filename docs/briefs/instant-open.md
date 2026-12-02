# Opening files instantly

**Status:** Next work on stack #17 (`talon` ← `ingestion` ← `lazy`). Each item
lands on `lazy`, or on a new branch stacked above it with `gh stack add`.

## Objective

`let trips = read_csv(...)` or `read_parquet(...)` returns before the analyst
notices, at any file size. Inspecting the result is instant, and a file
already opened costs nothing to open again. Rules are unchanged: one checker,
the CSV grammar in `docs/spec/tables.md`, first error in file order, and locks
that read the bytes.

Read first: [lazy execution](lazy-execution.md) (what is built, measured and
left), [parallel ingestion](parallel-ingestion.md), `docs/spec/performance.md`,
`docs/spec/session.md` (Evidence and locking), `AGENTS.md`.

## Where the time goes now

These are measured on the i7-12700H, natively on Windows, with a warm cache
unless noted. The machine was rarely idle, so compare old and new binaries in
alternating runs and report the minimum and median (see How to measure).

| Step | Cost |
|---|---|
| Check `trips.csv` (1.1 GB) | 0.52–0.66 s; WSL 0.45–0.50 s; one core 2.3 s |
| Check the 508 MB Parquet file | 0.52–0.67 s on a quiet machine: digest 0.21–0.26 s, then column scan 0.66–0.76 s under load |
| Check `trips24.csv` (24.5 GB, cold) | 13.6–14.2 s (1.8 GB/s; drive ceiling 3.48 GB/s) |
| Worker start and Polars import before the first result | about 1 s |
| Bind `trips.csv` in Polars (spool to Parquet) | 3.7 s for the spool, 5.6–9.5 s end to end |
| Bind the Parquet file in R, then a 3-column summary | 1.6 s, then 2.8 s |

## Work, in order of value

1. **Overlap the check and the worker.** Start the worker when the prompt
   appears (`Session.warm`), and send the `rp_read` or `rp_load` statement as
   soon as the checker knows the schema. Do not wait for the next command.
   Target: a bind costs the larger of the check and the scan, not their sum.
2. **Remember snapshots across sessions.** Persist each snapshot (digest,
   schema, evidence) in the user's cache directory, keyed by path, missing
   tokens, file identity (size, times, inode or file id) and compiler
   version. Reopening an unchanged file then costs one `stat`.
   - Keep the in-session rule: identity only decides whether to read again.
   - `:lock` and `rupam compile` still read the bytes.
   - Bound the cache by entries. State the rule in `docs/spec/performance.md`.
3. **Parquet: one read for digest and scan.**
   - Run `Blake3.file` and the column scan in one `Parallel.run`; today they
     run one after the other.
   - Open the file once per group of chunks, not once per chunk (about 1,700
     opens for the 508 MB file). The chunk grouping was tried and reverted
     before an alternating comparison finished, so it is unmeasured.
   - Then decode the Float chunks from the windows the digest already read.
4. **CSV per core.**
   - Today 0.48 GB/s per core; the target is 1 GB/s. The C walk
     (`walk_avx2`) is two thirds of the time and BLAKE3 a fifth.
   - Profile with `perf annotate` in WSL (`taskset -c 2`).
   - Likely costs: the branch per field end and the missing-token compare.
   - Classify a settled column in bulk.
5. **Spool CSV from the native read.** The Polars spool parses the CSV a second
   time in PyArrow (3.7 s for 1.1 GB). Instead, write Parquet parts in the
   checking read, which already holds every field boundary and type, and
   hand their paths to the worker. Exports keep `rp_read`.
6. **Cold large files.** Reach the drive's 3.48 GB/s: more reads in flight,
   and the per-core work above. Rerun `trips24.csv` cold after each change.
7. **Parquet NaN evidence.** Zstandard decoding is two thirds of the Parquet
   scan. When a column's NaN status is all that is missing, decode only
   until one is found (done per column today). Then evaluate a faster
   Zstandard decoder, kept in plain C.
8. **First page before the full bind.** Show the first window of a new binding
   from the snapshot's first rows while the row count is still being
   computed. Show the count when it arrives.

## How to measure

- Release builds. Run `rupam check FILE.rp` with the old and new binaries
  alternating, 15 times each, and report the minimum and median.
- Files: `C:\rupam-bench\trips.csv` (1.1 GB), `trips24.csv` (24.5 GB),
  `examples/large/trips.parquet` (508 MB).
- Report bind time end to end through `rupam repl` (pipe the source in),
  with the worker's peak memory and the size of its temporary folder.
- Keep a change only if the measurement improves. Record before and after in
  the commit message.

## Verification

Keep `test/unit/tabular_test.ml` (grammar property tests), `ingest_test.ml`,
`test/windows`, `cache.py` and `cache.R`, and the DuckDB and pyarrow
differentials green. A persisted snapshot needs a test for a file replaced
with the same size and a different time, and for one deleted and recreated.
Run every Linux suite and the native Windows `test/windows` before pushing.
