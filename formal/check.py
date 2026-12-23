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
        check=False,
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
        "calendar-arithmetic",
        "contextual-higher-order-helper",
        "count-empty-table",
        "distinct-count-with-missing",
        "distinct-keeps-one-missing-row",
        "distinct-keeps-only-columns",
        "empty-and-reversed-ranges",
        "filter-optional-condition",
        "first-and-last-with-missing",
        "grouped-mutate-missing-key",
        "groups-fixed-at-verb-entry",
        "helper-through-higher-order-helper",
        "inactive-branch-overflow",
        "join-duplicated-non-key",
        "kleene-logic",
        "left-join-coverage",
        "left-join-missing-keys",
        "lexical-policy-against-verb-policy",
        "lifting-over-vectors",
        "month-arithmetic-clamps",
        "presence-predicates",
        "presence-test-refines-branch",
        "reduction-inside-coalesce",
        "reduction-inside-conditional",
        "select-column-range",
        "skipping-missing-group",
        "sort-then-head",
        "sums-empty-and-missing-vectors",
        "text-order-by-bytes",
        "vectors-different-lengths",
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
