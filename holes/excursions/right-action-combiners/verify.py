#!/usr/bin/env python3
"""Verify the retained Hazel benefitPath v0 replay."""

from __future__ import annotations

import json
import sys
from pathlib import Path


EXPECTED_CASES = {
    "proposed-only": {
        "residuals": ["path-observation", "participant-confirmation", "harm-review"],
        "benefit_certified": False,
    },
    "observed-path-unconfirmed": {
        "residuals": ["participant-confirmation", "harm-review"],
        "benefit_certified": False,
    },
    "confirmed-without-harm-review": {
        "residuals": ["harm-review"],
        "benefit_certified": False,
    },
    "checked-benefit-path": {"residuals": [], "benefit_certified": True},
}


def main() -> int:
    path = Path(sys.argv[1]) if len(sys.argv) > 1 else Path("transcript.ndjson")
    # Hazel currently writes unrelated slow-parser diagnostics to stdout before
    # its protocol events.  Only complete JSON object lines are protocol input.
    events = [
        json.loads(line)
        for line in path.read_text().splitlines()
        if line.startswith("{") and line.endswith("}")
    ]
    looked = [event for event in events if event.get("status") == "looked"]
    snapshots = [event for event in events if event.get("status") == "snapshot"]
    assert len(looked) == 1, f"expected one looked event, got {len(looked)}"
    assert len(snapshots) == 1, f"expected one snapshot event, got {len(snapshots)}"
    assert looked[0]["value"] == snapshots[0]["value"], "look/snapshot value mismatch"
    assert looked[0]["open"] == [], "Hazel language holes remain"
    assert looked[0]["open_holes"] is False, "Hazel reports open holes"

    value = looked[0]["value"]
    for name, expected in EXPECTED_CASES.items():
        assert f'case_name="{name}"' in value, f"missing case {name}"
        case_start = value.index(f'case_name="{name}"')
        next_case = value.find("case_name=", case_start + 10)
        case = value[case_start : next_case if next_case >= 0 else len(value)]
        for residual in expected["residuals"]:
            assert f'"{residual}"' in case, f"{name} lost {residual}"
        all_residuals = {"path-observation", "participant-confirmation", "harm-review"}
        for residual in all_residuals - set(expected["residuals"]):
            assert f'"{residual}"' not in case, f"{name} fabricated {residual}"
        certified = str(expected["benefit_certified"]).lower()
        assert f"benefit_certified={certified}" in case, f"{name} certification mismatch"
        assert 'kind="proposed-benefit-path"' in case, f"{name} changed contribution kind"

    print("PASS benefitPath v0: 4 cases; residual sequence 3,2,1,0; certification only at 0")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
