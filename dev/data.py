import hashlib
import sys
import urllib.request
from pathlib import Path

import polars as pl

SOURCES = {
    "yellow_tripdata_2024-01.parquet": (
        "https://d37ci6vzurychx.cloudfront.net/trip-data/yellow_tripdata_2024-01.parquet",
        "c4d59da7bbc8abaeeeb1727947ee93d9891a71acb42854bd80db1571b2030510",
    ),
    "taxi_zone_lookup.csv": (
        "https://d37ci6vzurychx.cloudfront.net/misc/taxi_zone_lookup.csv",
        "1a99e105092230f8620f301edcca7f80d3080642ff404d28ed957d3fa222c8ed",
    ),
}


def sha256(path):
    digest = hashlib.sha256()
    with path.open("rb") as file:
        for block in iter(lambda: file.read(1 << 20), b""):
            digest.update(block)
    return digest.hexdigest()


def download(directory, name):
    url, expected = SOURCES[name]
    path = directory / name
    if path.exists() and sha256(path) == expected:
        return path
    partial = path.with_suffix(path.suffix + ".partial")
    with urllib.request.urlopen(url) as response, partial.open("wb") as file:
        while block := response.read(1 << 20):
            file.write(block)
    actual = sha256(partial)
    if actual != expected:
        partial.unlink()
        sys.exit(f"{url}: expected SHA-256 {expected}, got {actual}")
    partial.replace(path)
    return path


def trips(source):
    pickup = pl.col("tpep_pickup_datetime")
    dropoff = pl.col("tpep_dropoff_datetime")
    return pl.scan_parquet(source).select(
        vendor_id=pl.col("VendorID").cast(pl.Int64),
        pickup_date=pickup.dt.date(),
        dropoff_date=dropoff.dt.date(),
        minutes=(dropoff - pickup).dt.total_minutes(),
        passenger_count="passenger_count",
        trip_distance="trip_distance",
        rate_code=pl.col("RatecodeID"),
        store_and_forward=pl.col("store_and_fwd_flag"),
        pickup_location=pl.col("PULocationID").cast(pl.Int64),
        dropoff_location=pl.col("DOLocationID").cast(pl.Int64),
        payment_type="payment_type",
        fare_amount="fare_amount",
        extra="extra",
        mta_tax="mta_tax",
        tip_amount="tip_amount",
        tolls_amount="tolls_amount",
        improvement_surcharge="improvement_surcharge",
        total_amount="total_amount",
        congestion_surcharge="congestion_surcharge",
        airport_fee=pl.col("Airport_fee"),
    )


def zones(source):
    return pl.scan_csv(source).select(
        location_id=pl.col("LocationID").cast(pl.Int64),
        borough="Borough",
        zone="Zone",
        service_zone="service_zone",
    )


def main(directory):
    directory = Path(directory).resolve()
    downloads = directory / "downloads"
    taxi = directory / "taxi"
    downloads.mkdir(parents=True, exist_ok=True)
    taxi.mkdir(parents=True, exist_ok=True)
    yellow = download(downloads, "yellow_tripdata_2024-01.parquet")
    lookup = download(downloads, "taxi_zone_lookup.csv")
    outputs = [taxi / f"trips.{kind}" for kind in ("parquet", "csv", "arrow")]
    outputs.append(taxi / "zones.csv")
    if all(path.exists() for path in outputs):
        print(f"{taxi}: trips and zones exist")
        return
    frame = trips(yellow).collect()
    frame.write_parquet(taxi / "trips.parquet")
    frame.write_csv(taxi / "trips.csv")
    frame.write_ipc(
        taxi / "trips.arrow",
        compression="uncompressed",
        compat_level=pl.CompatLevel.oldest(),
    )
    zones(lookup).collect().write_csv(taxi / "zones.csv")
    for path in outputs:
        print(f"{path}: {path.stat().st_size} bytes")


main(*sys.argv[1:])
