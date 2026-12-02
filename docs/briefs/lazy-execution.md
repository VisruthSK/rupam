# Lazy execution and fast ingestion

**Status:** Built on three stacked branches; see [Handoff](#handoff).

## Objective

Binding, inspecting or sorting a large file costs what is shown, not what the
file holds. Checking costs one read of the file at hardware speed. Semantics
do not change: every diagnostic a full evaluation reports is still reported
when the binding is made.

Read first: `docs/spec/session.md` (Evidence and locking, Responsiveness),
`docs/spec/performance.md`, [parallel ingestion](parallel-ingestion.md),
[results](result-architecture.md) parts 1 to 3, `AGENTS.md`.

## The problem

`let trips = read_parquet(...)` on a 508 MB file (19.7M rows, 24 columns)
loaded every column into the worker, then wrote the whole table to an Arrow
file so the prompt could print a row count. Measured on 1M rows and scaled:
about 24 GB of worker memory and 5.9 GB of disk. Every later binding wrote
another full copy, and every check or completion could read the file again.

## What is built

**Rows on demand** (`lib/windowed.ml`, `lib/native/session.ml`).

- A table is *row-wise* when its source is a file or another row-wise
  binding and its stages are `filter`, `mutate` without `by` or reductions,
  `select`, `rename`, `slice_head`, key assertions, or `arrange` by
  expressions that cannot fail. Everything else (summaries, joins, `distinct`,
  pivots) is published whole, as before.
- A row-wise result is a `Windowed` result: the backend holds the table, the
  session asks for its row count, and pages are fetched as windows of 256 to
  4,096 rows and kept until another window replaces them. A column profile
  fetches that column only.
- The row count evaluates every computed column of the binding in the same
  query (`rp_rows`), so an overflow or an inexact conversion in a lazy column
  is reported when the binding is made.
- The viewer fetches windows off the input loop (`Rows_work` in
  `bin/console.ml`); cells not yet loaded show `…`, never `None`.
- `arrange` is stable on both targets (`maintain_order`), so windows of a
  sorted table neither repeat nor skip tied rows.

**Lazy sources** (`lib/runtime/polars.py`).

- Parquet is `scan_parquet` with the integer casts and NaN rule as
  expressions, in sessions and exports.
- A CSV under 512 MiB loads into memory. In a session a larger one is
  converted once, in 64 MiB blocks on a thread pool, to zstd Parquet parts in
  the worker's own directory (`rp_load`, `rp_spool`) and scanned from there.
  On `trips.csv` (1.1 GB) the parts take 0.07 GB and 3.7 s on four threads,
  against 0.8 GB and 2.5 s as one Arrow file, and queries on them are faster. `[session] convert_csv = false` turns it off.
- Quoted values that span lines load correctly at any size. PyArrow's default
  failed on them once a file exceeded one block.
- In R sessions a file binding is a source handle (`rp_source`). Each pipeline
  asks for the Parquet columns it uses (`Windowed.needed`, `rp_columns`); the
  row count comes from the footer and windows stream row groups (`rp_slice`).
  Exported scripts are unchanged.

**One cache, least recently used first** (`rp_hold`, `rp_use`, `rp_forget` in
both runtimes; `retain` in the session). Bounded by `[session] cache_mb`,
default 2048.

- In a session every table binding is a recipe the worker owns, and every
  reference goes through `rp_use(name)`, which marks the binding used. A
  binding used constantly survives any number of later bindings; the least
  recently used is dropped first and rebuilt from its recipe on next use.
- Polars: a binding that is not row-wise is collected once and kept in the
  cache; a row-wise binding stays a plan built when used, so it never pins
  another binding's table. Dropping a cached table frees it.
- R: computed tables and file columns loaded on demand share the cache.
- The session's published results are LRU under the same bound.

**Files that change on disk.** The session compares the content digest, so a
touched file does not reload. Before each command, and before a draft, a
changed input reloads everything: the worker restarts, accepted source is
rechecked against the new file, bindings that no longer check are dropped
with their diagnostics, and the prompt prints `PATH changed on disk;
reloaded`. A read that straddles a change is discarded with `input-changed`.
`:lock` always reads the bytes.

**One read per unchanged input** (`lib/native/snapshots.ml`). Checks and the
language server reuse a snapshot while the file's identity is unchanged.
Completion opens no file.

**Ingestion** (`lib/native/delimited.ml`, `tabular.ml`, `tabular_stubs.c`).
One C pass per slice finds structure with AVX2, SSE2 or NEON masks, checks
the grammar and classifies fields. The OCaml tokenizer only locates errors. Windows
arrive as four aligned parallel reads, bypassing the page cache for files of
4 GiB or more. A stray quote is reported at once instead of after 1 GiB.

## Measured

i7-12700H, 15.7 GB, native Windows unless noted, release builds, warm cache,
old and new binaries alternating. The machine was not idle.

| Workload | Before | After |
|---|---|---|
| Check `trips.csv` (1.1 GB) | 0.95–1.27 s | 0.52–0.66 s (2.1 GB/s) |
| Check `trips24.csv` (24.5 GB, cold) | 181 s (earlier session) | 13.6–14.2 s (1.8 GB/s), 175 MB |
| Check `trips.csv`, WSL, all cores | not measured | 0.45–0.50 s |
| Check `trips.csv`, WSL, one core | not measured | 2.3 s (0.48 GB/s) |
| Stray quote on line 2 of 300 MB | 14.8 s, 1 GB | 0.39 s, 155 MB |
| Bind the 508 MB Parquet file | about 24 GB (scaled) | 1.3–1.5 s warm, 0.3 GB |
| Then sort, filter, group, mutate it | not run (out of memory) | 0.4 s or less each; 0.66 GB peak |
| Check the 508 MB Parquet file, WSL | 0.85–0.91 s | 0.46 s |
| Bind the 508 MB Parquet file in R, then a grouped summary of 3 columns | over 4.85 GB, stopped | 1.6 s, then 2.8 s; 1.28 GB peak |
| Bind `trips.csv` in Polars | not measured | see the spool line above; 1 GB peak |

Pool start-up is 2–5 ms and idle domainslib workers spin, so a persistent
pool was measured and rejected. Raw warm read of `trips.csv`, one thread:
3.7–4.1 GB/s. Drive ceiling, unbuffered: 3.48 GB/s (measured 2026-11-27).

## Not built

1. **The cache bound is not a hard limit.**
   - Sizes are estimates (`estimated_size`, `object.size`).
   - The table being built or used is never evicted, so one result larger than
     the bound is kept while it is in use.
   - R evaluates eagerly, so a pipeline briefly holds its inputs and its
     output at once.
   - Memory Polars or Arrow keep in their own pools is not counted.
   - Use is recorded per binding, not per window or page.
2. **1 GB/s per core.** The C walk is two thirds of single-core time and
   BLAKE3 a fifth. The 5 GB/s in-memory target is not met (2.4 GB/s in WSL).
3. **dplyr.** CSV loads all its columns on first use. A row-wise binding is
   evaluated in full, not windowed lazily as in Polars, and a deep window
   decodes every row group before it.
4. **Parquet checks.** They decode Float pages to look for NaN when the file has
   no `nan_count` statistic (Polars writes none). Zstandard decoding is two
   thirds of the remaining 0.46 s in WSL. Natively on Windows the check is
   0.94–1.08 s, and the cause is not yet known: profile the digest and the
   decode separately there.
5. **Deep pages of a filter or sort** rescan the predicate or re-sort the
   leading rows (under 0.6 s on the file above). An index view
   ([results](result-architecture.md), part 3) makes them constant.
6. **Evidence in the read.** Locks still need counts, bounds and distinct
   values collected during the same read, and one canonical snapshot shared
   across preview, lock and export.
7. **The CSV spool** costs 3.7 s for 1.1 GB, against 2.5 s for an Arrow copy.
   Writing parts with the native reader's types and boundaries would remove a
   second parse.
8. **Grouped summaries in dplyr with many groups.** `summarize(..., by = id)`
   over 60,000 groups did not finish in over two minutes of R CPU on Windows; per-group
   evaluation of the checked reductions is the likely cost. Profile it.
9. **Measurements** on 16 cores, on an idle machine and on macOS.

## Verification

- `test/unit/tabular_test.ml`: the C pass accepts exactly what the tokenizer
  accepts and infers exactly what an independent statement of the grammar
  infers, over 120,000 generated files.
- `test/unit/ingest_test.ml`: stray quotes, records longer than a window,
  snapshots.
- `test/windows`: on both targets, pages of every row-wise case equal the full
  result in order, with ties and missing keys, at many offsets; overflow in a
  lazy column; changed files; dropped bindings; results recomputed after
  eviction under a 1 MB cache. Spooled CSV files equal whole reads at block
  sizes from one byte. `cache.py` and `cache.R`: a binding used throughout
  survives hundreds of later bindings and is built once; the least recently used is
  rebuilt on use; columns are dropped before the ones a pipeline needs.

## Handoff

| Branch | Base | Contents |
|---|---|---|
| `talon` (pull request 5) | `main` | readers, stray-quote fix, snapshots |
| `ingestion` | `talon` | native CSV pass, direct parallel reads |
| `lazy` | `ingestion` | rows on demand, lazy sources, reload on change |

Never merge `talon` without the owner's word. `docs/spec/session.md` and
`docs/spec/performance.md` on `lazy` state the rules above. On Windows run
dune natively with a build directory per task and never pipe it into `head`:
a closed pipe leaves dune holding its lock.
