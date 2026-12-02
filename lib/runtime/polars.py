import mmap
import os

import polars as pl
import pyarrow as pa
import pyarrow.csv as pacsv

ARROW_TYPES = {"Int64": pa.int64(), "Float64": pa.float64(), "Bool": pa.bool_(), "String": pa.string(), "Date": pa.date32()}


POLARS_TYPES = {"Int64": pl.Int64, "Float64": pl.Float64, "Bool": pl.Boolean, "String": pl.String, "Date": pl.Date}


def rp_csv(source, format, columns, missing, quoted, names=None):
    return pacsv.read_csv(
        source,
        read_options=pacsv.ReadOptions(column_names=names),
        parse_options=pacsv.ParseOptions(
            ignore_empty_lines=False, newlines_in_values=quoted, delimiter="\t" if format == "tsv" else ","
        ),
        convert_options=pacsv.ConvertOptions(
            column_types={name: ARROW_TYPES[kind] for name, kind in columns.items()},
            null_values=missing,
            strings_can_be_null=True,
        ),
    )


def rp_quoted(path):
    with open(path, "rb") as file, mmap.mmap(file.fileno(), 0, access=mmap.ACCESS_READ) as data:
        return data.find(b'"') >= 0


def rp_present_floats(frame):
    return frame.with_columns(pl.col(pl.Float64).fill_nan(None))


def rp_read(path, format, columns, missing):
    if format == "parquet":
        return rp_present_floats(
            pl.scan_parquet(path, glob=False, hive_partitioning=False).select(
                pl.col(name).cast(POLARS_TYPES[kind]) for name, kind in columns.items()
            )
        )
    return rp_present_floats(pl.from_arrow(rp_csv(path, format, columns, missing, rp_quoted(path))).lazy())


RP_IN_MEMORY = 512 << 20
RP_BLOCK = 64 << 20
rp_convert_csv = True


def rp_record_end(data, quoted):
    end = data.rfind(b"\n") + 1
    while quoted and end > 0 and data.count(b'"', 0, end) % 2:
        end = data.rfind(b"\n", 0, end - 1) + 1
    return end


def rp_blocks(path):
    carry = b""
    with open(path, "rb", buffering=0) as file:
        while block := file.read(RP_BLOCK):
            data = carry + block
            quoted = data.find(b'"') >= 0
            end = rp_record_end(data, quoted)
            carry = data[end:]
            if end:
                yield memoryview(data)[:end], quoted
    if carry:
        yield memoryview(carry), True


def rp_spool(path, format, columns, missing, target):
    import concurrent.futures
    import pyarrow.parquet as pq

    os.makedirs(target)
    names = None

    def convert(index, block, quoted, names):
        table = rp_csv(pa.BufferReader(block), format, columns, missing, quoted, names)
        pq.write_table(table, os.path.join(target, f"{index:08}.parquet"), compression="zstd", use_dictionary=False)

    workers = max(1, min(4, (os.cpu_count() or 2) // 2))
    with concurrent.futures.ThreadPoolExecutor(workers) as pool:
        pending = []
        for index, (block, quoted) in enumerate(rp_blocks(path)):
            if names is None:
                first = rp_csv(pa.BufferReader(block), format, columns, missing, quoted)
                names = first.column_names
                pq.write_table(first, os.path.join(target, f"{index:08}.parquet"), compression="zstd", use_dictionary=False)
                continue
            pending.append(pool.submit(convert, index, block, quoted, names))
            if len(pending) >= workers:
                pending.pop(0).result()
        for future in pending:
            future.result()
    return sorted(os.path.join(target, name) for name in os.listdir(target))


def rp_load(path, format, columns, missing):
    if format == "parquet" or not rp_convert_csv or os.path.getsize(path) < RP_IN_MEMORY:
        return rp_read(path, format, columns, missing)
    target = os.path.join(rp_directory, f"input-{len(os.listdir(rp_directory))}")
    return rp_present_floats(pl.scan_parquet(rp_spool(path, format, columns, missing, target), glob=False, hive_partitioning=False))


rp_cache_bytes = 2 << 30
rp_entries = {}
rp_clock = 0


class RpEntry:
    def __init__(self, build, eager):
        self.build, self.eager, self.data, self.size, self.used = build, eager, None, 0, 0


def rp_touch(entry):
    global rp_clock
    rp_clock += 1
    entry.used = rp_clock


def rp_evict(keep):
    resident = sorted((entry.used, name) for name, entry in rp_entries.items() if entry.data is not None)
    total = sum(rp_entries[name].size for _, name in resident)
    for _, name in resident:
        if total <= rp_cache_bytes:
            break
        if name != keep:
            entry = rp_entries[name]
            total -= entry.size
            entry.data, entry.size = None, 0


def rp_collect(name, entry):
    entry.data = entry.build().collect()
    entry.size = entry.data.estimated_size()
    rp_touch(entry)
    rp_evict(name)
    return entry.data


def rp_hold(name, build, eager):
    entry = rp_entries[name] = RpEntry(build, eager)
    if eager:
        rp_collect(name, entry)
    else:
        rp_touch(entry)


def rp_use(name):
    entry = rp_entries.get(name)
    if entry is None:
        return globals()[name]
    rp_touch(entry)
    if not entry.eager:
        return entry.build()
    return (entry.data if entry.data is not None else rp_collect(name, entry)).lazy()


def rp_forget(name):
    rp_entries.pop(name, None)


def rp_result(frame, path):
    data = frame.collect()
    data.write_ipc(path, compression="uncompressed", compat_level=pl.CompatLevel.oldest())
    return data.height


def rp_rows(frame, computed, path):
    frame.select(
        pl.len().cast(pl.Int64).alias("rows"),
        *[pl.col(name).null_count().alias(f"computed {i}") for i, name in enumerate(computed)],
    ).collect(engine="streaming").select("rows").write_ipc(path, compat_level=pl.CompatLevel.oldest())


def rp_window(frame, offset, limit, path):
    frame.slice(offset, limit).collect().write_ipc(path, compression="uncompressed", compat_level=pl.CompatLevel.oldest())


def rp_finite(series):
    if (series.is_infinite() | series.is_nan()).any():
        raise RupamError("arithmetic-overflow", "arithmetic overflow: a result is not finite")
    return series


def rp_covered(left, right, key, kind):
    sides = {"left": [(left, right)], "right": [(right, left)]}.get(kind, [(left, right), (right, left)])
    for rows, other in sides:
        if rows.join(other, on=key, how="anti", nulls_equal=False).select(pl.len()).collect().item():
            raise RupamError("join-keys", f"{kind}_join with unmatched = error found rows with no match on {key}")
    return left


def rp_assert_key(frame, columns):
    if frame.select(pl.any_horizontal(pl.col(columns).is_null().any())).collect().item():
        raise RupamError("not-a-key", f"{', '.join(columns)} is not a key: some rows are missing it")
    if frame.select(pl.struct(columns).is_duplicated().any()).collect().item():
        raise RupamError("not-a-key", f"{', '.join(columns)} is not a key: some rows repeat it")
    return frame


def rp_show_float(series):
    return pl.Series([None if v is None else repr(v) for v in series], dtype=pl.String)


def rp_formatter(spec):
    return lambda series: pl.Series([None if v is None else format(v, spec) for v in series], dtype=pl.String)


def rp_present(series):
    if series.null_count() > 0:
        raise ValueError("filter condition is missing and missing = error")
    return series


def rp_wider(data, ids, key, value, labels):
    frame = data.collect()
    if frame.filter(pl.col(key).is_null() | ~pl.col(key).is_in(labels)).height:
        raise ValueError("Unexpected pivot key")
    return frame.lazy().pivot(key, labels, index=ids, values=value)
