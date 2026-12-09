"""Check executable Lean cases against Rupam's shared conformance expectations."""

import json
import subprocess
import tomllib
from pathlib import Path


def main() -> None:
    formal = Path(__file__).resolve().parent
    fixtures = formal.parent / "test" / "conformance"
    subprocess.run(["lake", "build"], cwd=formal, check=True)
    run = subprocess.run(
        ["lake", "env", "lean", "-DwarningAsError=true", "--run", "Fixtures.lean"],
        cwd=formal,
        capture_output=True,
        text=True,
    )
    if run.returncode:
        raise SystemExit(run.stdout + run.stderr)
    cases: dict[str, dict[str, str]] = {}
    for line in run.stdout.splitlines():
        case, field, value = json.loads(line)
        observed = cases.setdefault(case, {})
        if field in observed:
            raise SystemExit(f"{case}: duplicate outcome field {field}")
        observed[field] = value
    if set(cases) != {
        "C08", "C100", "C101", "C105", "C107", "C110", "C119", "C123", "C124", "C138", "C139", "C14", "C15",
        "C152", "C16", "C165", "C17", "C18", "C32", "C36", "C37", "C38", "C52", "C53", "C54", "C55",
        "C56", "C57", "C67", "C70",
    }:
        raise SystemExit(f"Unexpected Lean fixtures: {cases}")
    for case, observed in cases.items():
        with (fixtures / f"{case}.toml").open("rb") as file:
            expected = tomllib.load(file)["expect"]
        if observed != expected:
            raise SystemExit(f"{case}: expected {expected!r}, got {observed!r}")
    print(f"Lean conformance: {len(cases)} fixtures passed")


if __name__ == "__main__":
    main()
