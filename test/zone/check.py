import random
import struct
import subprocess
import sys
import zoneinfo
from datetime import UTC, datetime, timedelta
from itertools import pairwise
from pathlib import Path

vendored = Path(__file__).resolve().parents[2] / "vendor" / "tzdata" / "data"
zoneinfo.reset_tzpath([vendored / "zoneinfo"])
epoch = datetime(1970, 1, 1)
second = timedelta(seconds=1)
first = (datetime(1, 1, 3) - epoch) // second
last = (datetime(9999, 12, 30) - epoch) // second
chosen = random.Random(20261231)


def listed_changes(content):
    counts = struct.unpack(">6l", content[20:44])
    isut, isstd, leap, times, types, characters = counts
    header = 44 + times * 5 + types * 6 + characters + leap * 8 + isstd + isut
    times = struct.unpack(">l", content[header + 32 : header + 36])[0]
    return struct.unpack(f">{times}q", content[header + 44 : header + 44 + 8 * times])


def ahead(zone, instant):
    at = (epoch + instant * second).replace(tzinfo=UTC).astimezone(zone)
    return at.utcoffset() // second


def local(zone, reading):
    at = (epoch + reading * second).replace(tzinfo=zone)
    early, late = (
        reading - at.replace(fold=fold).utcoffset() // second for fold in (0, 1)
    )
    shown = [at for at in (early, late) if at + ahead(zone, at) == reading]
    if not shown:
        return f"skipped {early}"
    if early == late or len(shown) == 1:
        return f"once {shown[0]}"
    return f"repeated {early} {late}"


def questions(zone, changes):
    instants = [chosen.randint(first, last) for _ in range(40)]
    instants += [chosen.randint(-(10**9), 5 * 10**9) for _ in range(40)]
    edges = [at for at in changes if first < at < last]
    for year in (2038, 2100, 2400, 9998):
        start = (datetime(year, 1, 1) - epoch) // second
        days = [start + day * 86400 for day in range(366)]
        edges += [
            edge(zone, before, after)
            for before, after in pairwise(days)
            if ahead(zone, before) != ahead(zone, after)
        ]
    for at in edges:
        instants += [at - 1, at]
        for offset in {ahead(zone, at - 1), ahead(zone, at)}:
            for near in (-3600, -1800, -1, 0, 1, 1800, 3600):
                yield "local", at + offset + near
    for instant in instants:
        yield "offset", instant
        yield "local", instant


def edge(zone, before, after):
    old = ahead(zone, before)
    while after - before > 1:
        middle = (before + after) // 2
        before, after = (
            (middle, after) if ahead(zone, middle) == old else (before, middle)
        )
    return after


fixed = [
    ("America/Los_Angeles", "local", datetime(2026, 3, 8, 2, 30), "skipped 1772965800"),
    (
        "America/Los_Angeles",
        "local",
        datetime(2026, 11, 1, 1, 30),
        "repeated 1793521800 1793525400",
    ),
    ("Europe/Dublin", "local", datetime(2026, 7, 1, 12), "once 1782903600"),
    ("Europe/Dublin", "local", datetime(2026, 12, 1, 12), "once 1796126400"),
    ("Asia/Tokyo", "local", datetime(2026, 7, 1, 9), "once 1782864000"),
    ("Pacific/Apia", "local", datetime(2011, 12, 30, 12), "skipped 1325282400"),
]

asked, expected = [], []
for name, kind, reading, answer in fixed:
    asked += [f"zone {name}", f"{kind} {(reading - epoch) // second}"]
    expected.append((name, asked[-1], answer))
for name in (vendored / "zones").read_text().split():
    zone = zoneinfo.ZoneInfo(name)
    content = (vendored / "zoneinfo" / name).read_bytes()
    asked.append(f"zone {name}")
    for kind, value in questions(zone, listed_changes(content)):
        asked.append(f"{kind} {value}")
        answer = str(ahead(zone, value)) if kind == "offset" else local(zone, value)
        expected.append((name, asked[-1], answer))

reply = subprocess.run(
    [sys.argv[1]], input="\n".join(asked), text=True, capture_output=True, check=True
)
found = reply.stdout.splitlines()
wrong = [
    f"{name}: {question} is {answer}, and Rupam says {given}"
    for (name, question, answer), given in zip(expected, found, strict=True)
    if given != answer
]
if wrong:
    sys.exit("\n".join([f"{len(wrong)} of {len(expected)} differ", *wrong[:20]]))
