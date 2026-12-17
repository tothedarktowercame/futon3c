import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parents[1] / "scripts"))
import paperprinter_hot_gap_coordinator as coordinator


def test_promotes_rules_once_and_preserves_refusals():
    value = {"sequence": [
        {"id": "rule", "state": "returned-rule", "return": "rule evidence"},
        {"id": "no-rule", "state": "returned-refused", "return": "typed refusal"},
    ]}
    transitions = coordinator.reconcile(value, "2026-12-17T04:00:00Z")
    assert transitions == [{"at": "2026-12-17T04:00:00Z", "id": "rule",
                            "from": "returned-rule", "to": "ready-sample-application",
                            "evidence": "rule evidence"}]
    assert value["sequence"][0]["state"] == "ready-sample-application"
    assert value["sequence"][1] == {
        "id": "no-rule", "state": "returned-refused", "return": "typed refusal"}
    assert coordinator.reconcile(value, "2026-12-17T04:01:00Z") == []
    assert len(value["history"]) == 1


def test_missing_return_evidence_blocks_instead_of_promoting():
    value = {"sequence": [{"id": "bad", "state": "returned-rule"}]}
    assert coordinator.reconcile(value, "2026-12-17T04:00:00Z") == []
    assert value["sequence"][0]["state"] == "blocked-missing-return-evidence"
