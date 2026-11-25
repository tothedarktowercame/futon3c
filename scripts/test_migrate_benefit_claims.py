"""Planted cases for migrate_benefit_claims.py, on a temp log and a planted evidence.json."""
import json, os, sys, tempfile, unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import cascade_records as R
import migrate_benefit_claims as M

EV = {"schema": "benefit-evidence-v1", "note": "planted",
      "documents": {"reel": {"path": "~/x/reel.txt", "sha256": "ab" * 32, "audience": "external"}},
      "records": [
          {"benefit": "B02", "kind": "claim", "doc": "reel", "date": "2026-11-23", "reader": "claude-5",
           "quote": "you should share in that success", "names": ["share"]},
          {"benefit": "B02", "kind": "claim", "doc": "reel", "date": "2026-11-23", "reader": "claude-5",
           "quote": "a quote whose reader chose no names", "names": []},
          {"benefit": "B05", "kind": "note", "doc": "reel", "date": "2026-11-23"}]}


class Migrate(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.d = os.path.join(self.tmp.name, "records")
        os.makedirs(self.d)
        self.ev = os.path.join(self.tmp.name, "evidence.json")
        with open(self.ev, "w") as f:
            json.dump(EV, f)

    def tearDown(self):
        self.tmp.cleanup()

    def test_each_claim_is_one_verified_record_and_non_claims_are_skipped(self):
        res = M.migrate(self.d, self.ev)
        self.assertEqual([r["status"] for r in res], ["appended", "appended"])
        recs = R.load(self.d)
        self.assertEqual({r["modality"] for r in recs}, {"verified"})
        self.assertEqual({r["sentence"]["object"] for r in recs}, {"benefit:B02"})
        self.assertIn([], [r["evidence"]["names"] for r in recs])   # kept; licensing decides

    def test_second_run_appends_nothing(self):
        M.migrate(self.d, self.ev)
        h = R.log_hash(self.d)
        self.assertEqual({r["status"] for r in M.migrate(self.d, self.ev)}, {"exists"})
        self.assertEqual(R.log_hash(self.d), h)

    def test_claims_move_no_R1_without_an_A_row(self):
        M.migrate(self.d, self.ev)
        A = {"version": "A-v1", "rows": [{"type": "agent uses product", "benefit": "benefit:B02",
                                          "seen-given-rung": {}, "origin": "placeholder"}]}
        moving, rest = R.partition(R.load(self.d), A, "benefit:B02")
        self.assertEqual((len(moving), len(rest)), (0, 2))

    def test_a_conflicting_type_declaration_is_refused(self):
        with open(os.path.join(self.d, "types.json"), "w") as f:
            json.dump({M.TYPE: dict(M.TYPE_DECL, channel="none")}, f)
        with self.assertRaisesRegex(R.Refused, "declared differently"):
            M.migrate(self.d, self.ev)


if __name__ == "__main__":
    unittest.main()
