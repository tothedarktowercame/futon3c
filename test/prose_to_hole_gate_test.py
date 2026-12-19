import copy, hashlib, importlib.util, json, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location("gate", ROOT / "scripts/prose_to_hole_gate.py")
gate = importlib.util.module_from_spec(spec); spec.loader.exec_module(gate)
GOLD = json.loads((gate.ACCOUNT / "account.json").read_text())[0]  # Q01/Q04 Inbox Zero

SOURCE = "# Inbox Zero\n\nWe want maintainers to stop losing work.\nThe gate checks status and age.\n"


class GateTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(); self.code = Path(self.tmp.name)
        (self.code / "r").mkdir(); (self.code / "r/doc.md").write_text(SOURCE)
        sha = hashlib.sha256(SOURCE.encode()).hexdigest()
        self.rec = {"entry": copy.deepcopy(GOLD), "cites": {
            r["id"]: {"path": "r/doc.md", "lines": [3, 4], "sha256": sha,
                      "excerpt": "We want maintainers to stop losing work.",
                      "reading": "the stated want is no lost work", "hole": "value-missing"}
            for r in GOLD["residuals"]}}

    def errs(self):
        return gate.check_cites(self.rec, code=self.code)

    def test_good_citations_pass(self):
        self.assertEqual(self.errs(), [])

    def test_stale_digest_fails(self):
        (self.code / "r/doc.md").write_text(SOURCE + "edited\n")
        self.assertTrue(any("sha256" in e for e in self.errs()))

    def test_excerpt_not_at_those_lines_fails(self):
        self.rec["cites"]["IZ-route"]["lines"] = [1, 2]
        self.assertTrue(any("IZ-route: excerpt" in e for e in self.errs()))

    def test_paraphrased_excerpt_fails(self):
        self.rec["cites"]["IZ-route"]["excerpt"] = "Maintainers should not lose work."
        self.assertTrue(any("IZ-route: excerpt" in e for e in self.errs()))

    def test_question_restating_the_want_fails(self):
        self.rec["entry"]["residuals"][0]["question"] = "we want maintainers to stop losing work"
        self.assertTrue(any("restates" in e for e in self.errs()))

    def test_want_unknown_may_restate(self):
        self.rec["entry"]["residuals"][0]["question"] = "we want maintainers to stop losing work"
        self.rec["cites"]["IZ-route"]["hole"] = "want-unknown"
        self.assertEqual(self.errs(), [])

    def test_missing_citation_and_unknown_hole_fail(self):
        del self.rec["cites"]["IZ-effort"]
        self.rec["cites"]["IZ-route"]["hole"] = "todo"
        e = self.errs()
        self.assertTrue(any("IZ-effort: no citation" in x for x in e))
        self.assertTrue(any("IZ-route: hole" in x for x in e))

    @unittest.skipUnless((gate.HAZEL / "demo/hazel_room.py").exists(), "needs ~/hazel")
    def test_hazel_admits_gold_and_refuses_bad_facet(self):
        self.assertEqual(gate.check_hazel(GOLD), [])
        bad = copy.deepcopy(GOLD); bad["residuals"][0]["facet"] = "vibes"
        self.assertTrue(any("invalid-residual-facet" in p for p in gate.check_hazel(bad)))


if __name__ == "__main__":
    unittest.main()
