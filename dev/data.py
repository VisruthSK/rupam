import io
import re
import sys
from pathlib import Path

import polars as pl

CITIES = [
    "Lisbon",
    "São Paulo",
    "Washington, D.C.",
    'Chicago "O\'Hare"',
    "Oslo",
    "Lima",
]
NOTE = (
    "Inspected at the depot after the evening shift; the driver reported a "
    "loose mirror, a sticking rear door and a ticket machine that printed "
    "faint receipts, all logged for the morning crew to check and sign off."
)
UNITS = {"K": 1 << 10, "M": 1 << 20, "G": 1 << 30}


def parse_size(text):
    match = re.fullmatch(r"(\d+)([KMG])", text)
    if not match:
        sys.exit(f"size {text!r}: expected a number and K, M or G, as 64M or 1G")
    return int(match[1]) * UNITS[match[2]]


def frame(rows):
    i = pl.col("i")
    return (
        pl.LazyFrame()
        .select(pl.int_range(0, rows, dtype=pl.Int64).alias("i"))
        .select(
            id=i,
            city=pl.lit(pl.Series(CITIES)).gather(i % len(CITIES)),
            day=pl.date(2020, 1, 1) + pl.duration(days=(i * 7919) % 3650),
            fare=pl.when(i % 17 == 0)
            .then(None)
            .otherwise(((i * 104729) % 400000) / 100),
            riders=pl.when(i % 11 == 0).then(None).otherwise((i * 31) % 1000),
            note=pl.when(i % 13 == 0)
            .then(None)
            .otherwise(pl.lit(NOTE).str.slice(0, (i * 37) % (len(NOTE) - 20) + 20)),
            express=i % 3 == 0,
        )
    )


def bytes_per_row():
    sample = 100_000
    buffer = io.BytesIO()
    frame(sample).collect().write_csv(buffer)
    return buffer.tell() / sample


def program(path, reader, data):
    path.write_text(f'let trips = {reader}("{data.as_posix()}")\n', encoding="utf-8")


def main(directory, size):
    directory = Path(directory).resolve()
    directory.mkdir(parents=True, exist_ok=True)
    csv = directory / f"{size}.csv"
    parquet = directory / f"{size}.parquet"
    program(directory / f"{size}-csv.rp", "read_csv", csv)
    program(directory / f"{size}-parquet.rp", "read_parquet", parquet)
    if csv.exists() and parquet.exists():
        print(f"{csv} and {parquet} exist")
        return
    rows = max(1, int(parse_size(size) / bytes_per_row()))
    frame(rows).sink_csv(csv)
    frame(rows).sink_parquet(parquet)
    for path in (csv, parquet):
        print(f"{path}: {rows} rows, {path.stat().st_size} bytes")


main(*sys.argv[1:])
