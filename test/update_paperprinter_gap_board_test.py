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
