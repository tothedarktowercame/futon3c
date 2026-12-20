import hashlib
import json
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts"))
import prose_to_hole_index as idx  # noqa: E402


def record(subject, sha, observed, residuals, path="m/M-x.md"):
    return {"subject_id": subject, "derived_for": None, "receipt_digest": subject + observed,
            "observed_at": observed, "checker": {"verdict": "proposal-valid"},
            "source": {"path": path, "sha256": sha},
            "entry": {"residuals": residuals},
            "cites": {r["id"]: {"hole": "value-missing", "span": {"lines": [1, 1]}} for r in residuals}}


def res(rid, act="advanceable", op="do x", done="x done", **kw):
    return {"id": rid, "actionability": act, "resolver": "agent", "next_operation": op,
            "completion_predicate": done, "residual_key": rid.lower(), "lineage_id": "l#" + rid, **kw}


class IndexTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        t = Path(self.tmp.name)
        self.code, self.items = t / "code", t / "items"
        (self.code / "m").mkdir(parents=True)
        (self.code / "m/M-x.md").write_text("now\n")
        (self.code / "m/M-y.md").write_text("old\n")
        now = hashlib.sha256(b"now\n").hexdigest()

        def put(item, rec):
            (self.items / item).mkdir(parents=True)
            (self.items / item / "record.v2.json").write_text(json.dumps(rec))
        put("a", record("mission:M-x", now, "2026-12-20T02", [res("R1"), res("R2", op=""),
                                                              res("R3", act="required-operator"),
                                                              res("R4", defaulted=["resolver"])]))
        put("b", record("mission:M-x", now, "2026-12-19T01", [res("R1")]))          # older proposal
        put("c", record("mission:M-y", "0" * 64, "2026-12-20T02", [res("R1")], path="m/M-y.md"))

    def tearDown(self):
        self.tmp.cleanup()

    def test_only_current_concrete_advanceable_latest_residuals_are_nominable(self):
        rows = idx.build(self.items, self.code)
        nom = {(r["subject_id"], r["residual_id"], r["record"].split("/")[-2]) for r in rows if idx.nominable(r)}
        # R2 has no operation, R3 needs Joe, R4 has a defaulted field, item b is superseded,
        # M-y's source bytes changed since its proposal
        self.assertEqual(nom, {("mission:M-x", "R1", "a")})
        self.assertTrue(all(r["superseded"] for r in rows if "/b/" in r["record"]))
        self.assertTrue(all(r["source_current"] is False for r in rows if r["subject_id"] == "mission:M-y"))

    def test_summary_binds_the_index_bytes(self):
        out = Path(self.tmp.name) / "out"
        s = idx.write(idx.build(self.items, self.code), out)
        self.assertEqual(s["sha256"], hashlib.sha256((out / "index.jsonl").read_bytes()).hexdigest())
        self.assertEqual((s["nominable"], s["stale_sources"], s["proposals"]), (1, 1, 3))


if __name__ == "__main__":
    unittest.main()
