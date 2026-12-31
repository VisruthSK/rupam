import concurrent.futures
import hashlib
import json
import pathlib
import subprocess
import tempfile
import time
import tomllib

TARGETS = ["python-polars", "r-tidypolars", "r-dplyr"]


def run(*arguments, **options):
    return subprocess.run(
        arguments, capture_output=True, text=True, check=False, **options
    )


def fixtures():
    found = {}
    for path in sorted(pathlib.Path("test/conformance").glob("*.toml")):
        text = path.read_text()
        case = tomllib.loads(text)
        source = case.get("run", {}).get("source")
        expect = case.get("expect", {})
        if case.get("status") == "active" and source and "value" in expect:
            found[path.stem] = (text, source)
    return found


def compiled(job):
    name, source, target = job
    with tempfile.TemporaryDirectory() as folder:
        root = pathlib.Path(folder)
        (root / ".here").touch()
        (root / "conformance").symlink_to(pathlib.Path("test/conformance").resolve())
        (root / "study.rp").write_text(source)
        rupam = str(pathlib.Path("_build/default/bin/rupam_cli.exe").resolve())
        run(rupam, "lock", "-t", target, "study.rp", cwd=root)
        result = run(rupam, "compile", "-t", target, "study.rp", cwd=root)
        text = result.stdout.replace(folder, "")
    return name, target, result.returncode, hashlib.sha256(text.encode()).hexdigest()


commits = run(
    "git", "log", "--first-parent", "-24", "--format=%H", "HEAD"
).stdout.split()[::-1]
previous = None
report = pathlib.Path("profile/stable.jsonl")
deadline = time.time() + 50 * 60
for commit in commits:
    if time.time() > deadline:
        break
    run("git", "checkout", "-qf", commit)
    build = run("dune", "build", "bin/rupam_cli.exe", "--display=quiet")
    row = {"commit": commit[:9], "built": build.returncode == 0}
    if build.returncode == 0:
        cases = fixtures()
        jobs = [
            (name, source, t) for name, (_, source) in cases.items() for t in TARGETS
        ]
        with concurrent.futures.ThreadPoolExecutor(4) as pool:
            results = list(pool.map(compiled, jobs))
        now = {(n, t): (cases[n][0], h) for n, t, code, h in results if code == 0}
        row["compiled"] = len(now)
        row["failed"] = len(results) - len(now)
        if previous:
            for target in TARGETS:
                keys = [k for k in now if k[1] == target]
                same = [k for k in keys if previous.get(k) == now[k]]
                row[target] = [len(same), len(keys)]
        previous = now
    with report.open("a") as out:
        out.write(json.dumps(row) + "\n")
