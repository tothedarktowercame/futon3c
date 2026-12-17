import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parents[1] / "scripts"))
import paperprinter_hot_gap_coordinator as coordinator


def test_promotes_rules_and_routes_refusals_once():
    value = {"sequence": [
        {"id": "rule", "state": "returned-rule", "return": "rule evidence"},
        {"id": "no-rule", "state": "returned-refused", "return": "typed refusal"},
    ]}
    transitions = coordinator.reconcile(value, "2026-12-17T04:00:00Z")
    assert [(row["id"], row["to"]) for row in transitions] == [
        ("rule", "ready-sample-application"),
        ("no-rule", "ready-cold-assessment"),
    ]
    assert value["sequence"][0]["state"] == "ready-sample-application"
    refusal = value["sequence"][1]
    assert refusal["state"] == "ready-cold-assessment"
    assert refusal["return"] == "typed refusal"
    assert "not-a-problem" in refusal["closure_contract"]
    assert coordinator.reconcile(value, "2026-12-17T04:01:00Z") == []
    assert len(value["history"]) == 2


def test_refusal_gets_family_specific_cold_action():
    value = {"sequence": [{
        "id": "render", "family": "render-determinism",
        "state": "returned-refused", "return": "shared symptom",
    }]}
    coordinator.reconcile(value, "2026-12-17T04:00:00Z")
    item = value["sequence"][0]
    assert item["state"] == "ready-cold-assessment"
    assert "STRICT_COLD_RENDER" in item["next_gate"]


def test_missing_return_evidence_blocks_instead_of_promoting():
    value = {"sequence": [{"id": "bad", "state": "returned-rule"}]}
    assert coordinator.reconcile(value, "2026-12-17T04:00:00Z") == []
    assert value["sequence"][0]["state"] == "blocked-missing-return-evidence"
