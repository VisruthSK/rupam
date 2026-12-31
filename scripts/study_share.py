import os
import pathlib
import resource
import subprocess
import time

ROOT = pathlib.Path("_build/default/test").resolve()
RUNS = [
    ("conformance-reference", ROOT, ["./conformance.exe"]),
    ("conformance-python", ROOT, ["./conformance.exe", "--target", "python-polars"]),
    ("conformance-tidypolars", ROOT, ["./conformance.exe", "--target", "r-tidypolars"]),
    ("conformance-dplyr", ROOT, ["./conformance.exe", "--target", "r-dplyr"]),
    ("differential", ROOT / "differential", ["./differential.exe"]),
]
TICKS = os.sysconf("SC_CLK_TCK")
for name, directory, command in RUNS:
    before = resource.getrusage(resource.RUSAGE_CHILDREN)
    start = time.time()
    child = subprocess.Popen(
        command, cwd=directory, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL
    )
    own = 0.0
    while child.poll() is None:
        try:
            fields = (
                pathlib.Path(f"/proc/{child.pid}/stat")
                .read_text()
                .rsplit(")", 1)[1]
                .split()
            )
            own = max(own, (int(fields[11]) + int(fields[12])) / TICKS)
        except (OSError, IndexError):
            pass
        time.sleep(0.1)
    after = resource.getrusage(resource.RUSAGE_CHILDREN)
    total = after.ru_utime + after.ru_stime - before.ru_utime - before.ru_stime
    wall = time.time() - start
    print(
        f"{name} status {child.returncode} wall {wall:.1f} own-cpu {own:.1f} all-cpu {total:.1f}"
    )
