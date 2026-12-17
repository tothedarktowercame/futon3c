import sys
from datetime import datetime, timezone
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parents[1] / "scripts"))
import update_paperprinter_gap_board as board


def test_board_distinguishes_candidate_from_validated_closure():
    state = {"updated_at": "2026-12-17T00:00:00Z", "tasks": {
        "live": {"page": "a", "kind": "repair", "agent": "codex-1", "core_limit": 4,
                 "status": "dispatched", "dispatched_at": "2026-12-17T00:00:00Z", "job_id": "j1"},
        "candidate": {"page": "b", "kind": "repair", "agent": "codex-2", "core_limit": 4,
                      "status": "terminal", "terminal_state": "done"},
        "closed": {"page": "c", "kind": "review", "agent": "codex-3", "core_limit": 4,
                   "status": "terminal", "terminal_state": "done",
                   "qc_outcome": {"disposition": "PASS"}},
    }}
    value = board.build(state, [{"task_id": "queued", "page": "d", "kind": "repair",
                                 "agent": "codex-4", "core_limit": 1}],
                        datetime(2026, 12, 17, 0, 5, tzinfo=timezone.utc))
    assert value["active_cores"] == 4
    assert value["active"][0]["elapsed_seconds"] == 300
    assert value["counts"]["candidate_awaiting_validation"] == 1
    assert value["counts"]["validated_closed"] == 1
    assert value["queue"][0]["position"] == 1


def test_shared_repairs_form_batch_opportunity_but_reviews_do_not():
    queue = [
        {"task_id": "a-html-whitespace-repair", "page": "a", "kind": "repair",
         "prompt": "fix trailing-space producer", "agent": "c1", "core_limit": 4},
        {"task_id": "b-html-whitespace-repair", "page": "b", "kind": "repair",
         "prompt": "fix trailing-space producer", "agent": "c2", "core_limit": 4},
        {"task_id": "c-html-whitespace-review", "page": "c", "kind": "review",
         "prompt": "review trailing-space producer", "agent": "c3", "core_limit": 4},
    ]
    result = board.build({"tasks": {}}, queue)
    assert result["batch_opportunities"] == [{
        "family": "html-whitespace-producer", "tasks": 2, "pages": ["a", "b"],
        "page_count": 2, "serial_core_demand": 8,
        "gate": ("load retained formal structures once; map shared repair; "
                 "serialize affected nodes; independent PASS per affected page"),
    }]


def test_acceptance_contract_terms_do_not_override_named_defect_family():
    task = {"task_id": "p-html-whitespace-repair", "prompt":
            "also verify markers transport inventory trust and semantic prose"}
    assert board.gap_family(task) == "html-whitespace-producer"


def test_blocked_and_failure_qc_outcomes_are_not_awaiting_validation():
    state = {"tasks": {
        "blocked": {"status": "terminal", "terminal_state": "done",
                    "qc_outcome": {"disposition": "BLOCKED"}},
        "failure": {"status": "terminal", "terminal_state": "done",
                    "qc_outcome": {"disposition": "FAILURE"}},
    }}
    value = board.build(state, [])
    assert value["counts"]["blocked"] == 1
    assert value["counts"]["failed"] == 1
    assert value["counts"]["candidate_awaiting_validation"] == 0
