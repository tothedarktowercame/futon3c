import json
from pathlib import Path
from tempfile import TemporaryDirectory
import unittest

import numpy as np

from lu_e12_replay import replay, scan, score, situation_id, summary


class E12ReplayTest(unittest.TestCase):
    def test_target_and_later_evidence_do_not_enter_the_neighbours(self):
        rows = [("target", "p/a", 1, -1, "verdict"),
                ("later", "p/a", 11, -1, "use"),
                ("same-time", "p/a", 10, -1, "use"),
                ("earlier", "p/a", 9, 1, "use"),
                ("unrelated", "p/b", 8, -1, "verdict"),
                ("below-cutoff", "p/a", 7, -1, "verdict")]
        vectors = np.array([[1], [1], [1], [0.8], [0.5], [0.34]])
        self.assertEqual((0.8, 2, 1, 1), score(rows, vectors, np.array([1]),
                                               {"id": "target", "pattern": "p/a", "created": 10}))

    def test_text_fault_is_not_a_feedback_target_and_exact_verdict_id_is_used(self):
        with TemporaryDirectory() as directory:
            root = Path(directory)
            created = "2026-12-07T00:00:00Z"
            after = "2026-12-07T00:00:01Z"
            base = {"origin": "operator", "source_text": "operator turn", "created_at": created}
            use = {"source": "line", "outcome": "rejected", "pattern": "p/a", "at": after}
            (root / "turn-fault.json").write_text(json.dumps({**base, "pattern_use": {
                **use, "rejection_kind": "text"}}))
            (root / "turn-control.json").write_text(json.dumps({**base, "pattern_use": use,
                "lu_memory": {"at": after}, "pattern_verdicts": {"at": after,
                    "patterns": [{"pattern": "p/a", "status": "void"}]}}))
            targets, verdicts = scan(root)
            self.assertEqual(["turn-control"], [r["id"] for r in targets])
            self.assertEqual([situation_id("turn-control", "p/a", created)], list(verdicts))

    def test_replay_rebuilds_the_baseline_from_archived_text_not_sidecar_metadata(self):
        class TestModel:
            def encode(self, texts):
                if list(texts) != ["verified quote", "operator turn"]:
                    raise AssertionError("use the archived text and embed it once")
                return np.array([[1], [1]])

        target = {"id": "new", "pattern": "p/a", "outcome": "applied", "created": 3,
                  "settled": 4, "source": "operator turn", "session": "s"}
        verdicts = {"e1": ("old", "p/a", 2, "void", "verified quote")}
        rows, count, conflicts = replay([target], verdicts, {"ids": ["e1"]},
                                        TestModel(), reconstruct=True)
        self.assertEqual(1, count)
        self.assertIsNone(conflicts)
        self.assertEqual(-0.5, rows[0]["verdict_score"])
        self.assertEqual(-0.5, rows[0]["e12_score"])
        self.assertEqual(0, rows[0]["use_near"])
        with self.assertRaisesRegex(ValueError, "no receipt-backed verdicts"):
            replay([target], verdicts, {"ids": ["unmatched"]}, TestModel(), reconstruct=True)

    def test_repaired_replay_uses_indexed_vector_and_excludes_conflicting_status(self):
        class QueryModel:
            def encode(self, texts):
                if list(texts) != ["operator turn"]:
                    raise AssertionError("must not re-embed indexed verdicts")
                return np.array([[1.]])

        target = {"id": "turn-target", "pattern": "p/a", "outcome": "applied", "created": 4,
                  "settled": 5, "source": "operator turn", "session": "s"}
        verdicts = {"e1": ("turn-old", "p/a", 1, "void", "unused"),
                    "e2": ("turn-conflict", "p/a", 2, "occurrence", "unused")}
        state = {"ids": ["e1", "e2"], "vectors": np.array([[0.5], [1.]]),
                 "situations": [{"id": "e1", "record": "turn-old", "pattern": "p/a", "status": "void"},
                                {"id": "e2", "record": "turn-conflict", "pattern": "p/a", "status": "void"}]}
        rows, joined, conflicts = replay([target], verdicts, state, QueryModel())
        self.assertEqual((1, 1), (joined, conflicts))
        self.assertEqual(-0.25, rows[0]["verdict_score"])
        self.assertEqual(-0.25, rows[0]["e12_score"])
        state["situations"][0]["record"] = None
        with self.assertRaisesRegex(ValueError, "invalid indexed verdict metadata"):
            replay([target], verdicts, state, QueryModel())

    def test_new_negatives_exclude_already_negative_and_insufficient_coverage(self):
        def row(old, new, n):
            return {"outcome": "applied", "verdict_score": old, "verdict_near": 3,
                    "e12_score": new, "e12_near": n,
                    "use_near": 1, "same_pattern_use_near": 1}

        used = summary([row(-1, -1, 3), row(0, -1, 3), row(0, -1, 2)])["used"]
        self.assertEqual(2, used["feedback_negative"])
        self.assertEqual(1, used["newly_negative"])
        self.assertEqual(1, used["insufficient_neighbours"])


if __name__ == "__main__":
    unittest.main()
