import json
import math
import os
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
PROGRAMS = ROOT / "_build" / "bench"
TARGETS = ("r-tidypolars", "r-dplyr", "python-polars")
SUFFIX = {"r-tidypolars": ".R", "r-dplyr": ".R", "python-polars": ".py"}
EXE = ".exe" if sys.platform == "win32" else ""


def git(*args):
    return subprocess.run(
        ["git", *args], cwd=ROOT, check=True, capture_output=True, text=True
    ).stdout.strip()


def bash():
    if sys.platform != "win32":
        return "bash"
    return str(Path(git("--exec-path")).parents[2] / "usr" / "bin" / "bash.exe")


def dev(*args):
    subprocess.run([bash(), "scripts/dev", *args], cwd=ROOT, check=True)


def bench():
    return (
        Path(git("rev-parse", "--path-format=absolute", "--git-common-dir")).parent
        / "bench"
    )


def installed(name):
    return ROOT / "_build" / "install" / "default" / "bin" / f"{name}{EXE}"


def rupam(command, target, name, *args):
    subprocess.run(
        [
            str(installed("rupam")),
            command,
            "--target",
            target,
            *args,
            PROGRAMS.relative_to(ROOT).joinpath(name).as_posix(),
        ],
        cwd=ROOT,
        check=True,
        stdout=subprocess.DEVNULL,
    )


def program(name, text):
    (PROGRAMS / name).write_text(text, encoding="utf-8", newline="\n")


def prepare():
    dev("build", "--release")
    dev("data")
    data = bench() / "taxi"
    PROGRAMS.mkdir(parents=True, exist_ok=True)
    subprocess.run([str(installed("rupam-dev")), "programs", str(PROGRAMS)], check=True)
    trips = (data / "trips.parquet").as_posix()
    program("trips.rp", f'let trips = read_parquet("{trips}")\n')
    program(
        "trips-csv.rp",
        f'let trips = read_csv("{(data / "trips.csv").as_posix()}")\n',
    )
    rupam("lock", "r-tidypolars", "scaled.rp")
    zones = (data / "zones.csv").as_posix()
    for target in TARGETS:
        totals = (PROGRAMS / f"zones-{target}.parquet").as_posix()
        name = f"groups-{target}"
        program(
            f"{name}.rp",
            f'let trips = read_parquet("{trips}")\n'
            f'let zones = read_csv("{zones}") |> assert_key(location_id)\n'
            "let busiest = trips\n"
            "  |> left_join(zones, by = (pickup_location == location_id), "
            "relationship = many_to_one)\n"
            "  |> summarize(rides = n(), revenue = sum(total_amount), "
            "tips = sum(tip_amount), by = zone, missing = skip)\n"
            f'write_parquet(busiest, "{totals}")\n',
        )
        rupam("lock", target, f"{name}.rp")
        rupam(
            "compile",
            target,
            f"{name}.rp",
            "--output",
            str(PROGRAMS / f"{name}{SUFFIX[target]}"),
        )
    keep = revision(git("rev-parse", "HEAD"))
    if keep.exists():
        shutil.rmtree(keep, onexc=writable)
    shutil.copytree(PROGRAMS, keep / "programs")
    binary = keep / f"rupam-dev{EXE}"
    shutil.copyfile(installed("rupam-dev"), binary)
    binary.chmod(0o755)


def writable(remove, path, _):
    os.chmod(path, 0o755)
    remove(path)


def revision(sha):
    return bench() / "revisions" / sha


def evict_windows(path):
    import ctypes
    from ctypes import wintypes

    kernel32 = ctypes.WinDLL("kernel32", use_last_error=True)
    kernel32.CreateFileW.restype = wintypes.HANDLE
    kernel32.CreateFileW.argtypes = [
        wintypes.LPCWSTR,
        wintypes.DWORD,
        wintypes.DWORD,
        wintypes.LPVOID,
        wintypes.DWORD,
        wintypes.DWORD,
        wintypes.HANDLE,
    ]
    generic_read = 0x80000000
    share_all = 0x1 | 0x2 | 0x4
    open_existing = 3
    no_buffering = 0x20000000
    handle = kernel32.CreateFileW(
        str(path), generic_read, share_all, None, open_existing, no_buffering, None
    )
    if handle == wintypes.HANDLE(-1).value:
        raise ctypes.WinError(ctypes.get_last_error())
    kernel32.CloseHandle(handle)


def evict_linux(path):
    fd = os.open(path, os.O_RDONLY)
    try:
        os.posix_fadvise(fd, 0, 0, os.POSIX_FADV_DONTNEED)
    finally:
        os.close(fd)


def evict(file):
    path = (bench() / "taxi" / file).resolve()
    if sys.platform == "win32":
        evict_windows(path)
    elif sys.platform == "darwin":
        subprocess.run(["sudo", "--non-interactive", "purge"], check=True)
    else:
        evict_linux(path)


def measured(binary, *args):
    done = subprocess.run(
        [str(binary), *args],
        cwd=binary.parent,
        capture_output=True,
        text=True,
        encoding="utf-8",
        check=False,
    )
    if done.returncode != 0:
        print(f"{binary} {args[0]} failed:\n{done.stderr}", file=sys.stderr)
        return None
    return json.loads(done.stdout)


def collect(revisions, rounds):
    arrow = (bench() / "taxi" / "trips.arrow").as_posix()
    binaries = {
        name: revision(sha) / f"rupam-dev{EXE}" for name, sha in revisions.items()
    }
    work, stages = {}, {name: [] for name in revisions}
    for name, binary in binaries.items():
        if binary.exists():
            programs = binary.parent / "programs"
            work[name] = measured(
                binary, "work", str(programs / "trips.rp"), str(programs / "scaled.rp")
            )
    for _ in range(rounds):
        for name, binary in binaries.items():
            if binary.exists():
                result = measured(binary, "measure", "--arrow", arrow)
                if result:
                    stages[name].append(result["stages"])
    return work, stages


def median(values):
    values = sorted(v for v in values if v is not None)
    if not values:
        return None
    middle = len(values) // 2
    if len(values) % 2:
        return values[middle]
    return (values[middle - 1] + values[middle]) / 2


def summarize(rounds):
    estimates = {}
    for stages in rounds:
        for stage in stages:
            entry = estimates.setdefault(stage["name"], {"ns": [], "words": []})
            entry["ns"].append(stage["nanoseconds"])
            entry["words"].append(stage["minor_words"])
    return {
        name: (median(entry["ns"]), median(entry["words"]))
        for name, entry in estimates.items()
    }


def duration(ns):
    if ns is None:
        return "–"
    for unit, scale in (("s", 1e9), ("ms", 1e6), ("µs", 1e3)):
        if ns >= scale:
            return f"{ns / scale:.3g} {unit}"
    return f"{ns:.3g} ns"


def words(count):
    if count is None:
        return "–"
    for unit, scale in (("G", 1e9), ("M", 1e6), ("k", 1e3)):
        if count >= scale:
            return f"{count / scale:.3g}{unit}"
    return f"{count:.3g}"


def change(base, head):
    if base is None or head is None or base == 0:
        return ""
    return f"{(head - base) / base:+.1%}"


def growth(estimates):
    series = {}
    for name, (ns, _) in estimates.items():
        stem, _, last = name.rpartition(" ")
        if last.isdigit() and ns:
            series.setdefault(stem, []).append((int(last), ns))
    slopes = {}
    for stem, points in series.items():
        if len(points) < 2:
            continue
        xs = [math.log(n) for n, _ in points]
        ys = [math.log(t) for _, t in points]
        mx, my = sum(xs) / len(xs), sum(ys) / len(ys)
        slope = sum((x - mx) * (y - my) for x, y in zip(xs, ys)) / sum(
            (x - mx) ** 2 for x in xs
        )
        slopes[stem] = slope
    return slopes


def stage_table(stages):
    base = summarize(stages.get("base", []))
    head = summarize(stages.get("head", []))
    lines = [
        "| stage | base time | head time | change | base minor words | head minor words | change |",
        "|---|---:|---:|---:|---:|---:|---:|",
    ]
    for name in head or base:
        b_ns, b_w = base.get(name, (None, None))
        h_ns, h_w = head.get(name, (None, None))
        lines.append(
            f"| {name} | {duration(b_ns)} | {duration(h_ns)} | {change(b_ns, h_ns)} "
            f"| {words(b_w)} | {words(h_w)} | {change(b_w, h_w)} |"
        )
    slopes = {"base": growth(base), "head": growth(head)}
    lines += [
        "",
        "Growth: the exponent k in time ∝ size^k, fitted over each indexed stage.",
        "",
        "| stage | base k | head k |",
        "|---|---:|---:|",
    ]
    for stem in slopes["head"] or slopes["base"]:
        b, h = slopes["base"].get(stem), slopes["head"].get(stem)
        lines.append(
            f"| {stem} | {'–' if b is None else f'{b:.2f}'} | {'–' if h is None else f'{h:.2f}'} |"
        )
    return lines


def work_table(work):
    def counts(name):
        steps = (work.get(name) or {}).get("work", [])
        return {step["step"]: step["counts"] for step in steps}

    base, head = counts("base"), counts("head")
    lines = ["| step | work | base | head |", "|---|---|---:|---:|"]
    for step in head or base:
        events = head.get(step) or base.get(step) or {}
        for event in events:
            b = base.get(step, {}).get(event)
            h = head.get(step, {}).get(event)
            if not b and not h:
                continue
            marker = " **changed**" if b is not None and b != h else ""
            lines.append(
                f"| {step} | {event} | {'–' if b is None else b} | {'–' if h is None else h}{marker} |"
            )
    return lines


def report(base, head, rounds="3"):
    sys.stdout.reconfigure(encoding="utf-8")
    work, stages = collect({"base": base, "head": head}, int(rounds))
    print(
        "\n".join(
            [
                "#### Work per session step",
                "",
                "Exact counts from `rupam-dev work`; the shipped `rupam` counts nothing.",
                "",
                *work_table(work),
                "",
                f"#### Stages, median of {rounds} interleaved bechamel runs",
                "",
                "Time is an OLS estimate per run; minor words are allocated words per run.",
                "",
                *stage_table(stages),
            ]
        )
    )


COMMANDS = {"prepare": prepare, "evict": evict, "report": report}

if len(sys.argv) < 2 or sys.argv[1] not in COMMANDS:
    sys.exit("usage: bench.py prepare | evict FILE | report BASE HEAD [ROUNDS]")
COMMANDS[sys.argv[1]](*sys.argv[2:])
