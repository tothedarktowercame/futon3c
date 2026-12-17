import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parents[1] / "scripts"))
import paperprinter_hot_gap_wake as wake


def test_terminal_job_states_are_explicit():
    assert wake.TERMINAL == {"done", "failed", "cancelled", "timed-out"}
    assert "running" not in wake.TERMINAL
