import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parents[1] / "scripts"))
import paperprinter_hot_gap_wake as wake


def test_terminal_job_states_are_explicit():
    assert wake.TERMINAL == {"done", "failed", "cancelled", "timed-out"}
    assert "running" not in wake.TERMINAL


def test_latest_successor_job_wins():
    assert wake.latest_job_id({"job_id": "j0", "successor_job_id": "j1",
                               "successor2_job_id": "j2"}) == "j2"


def test_terminal_and_rearm_holds_are_quiescent():
    assert not wake.actionable({"state": "validated-fixed"})
    assert not wake.actionable({"state": "closed-not-a-problem"})
    assert not wake.actionable({"state": "blocked-authority-decision",
                                "rearm_condition": "Joe decides"})
    assert wake.actionable({"state": "blocked-authority-decision"})
    assert wake.actionable({"state": "dispatched-repair"})
