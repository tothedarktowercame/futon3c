"""Planted cases for the substrate-2 census header (claude-5, 2026-11-24)."""
import os, sys, unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import substrate2_census as S

# Trimmed from a real census answer (2026-11-24T17:05Z, watermark 75361), converted to JSON
# the way fetch_census converts it (keywords become ":"-prefixed strings via cheshire).
RAW = {"status": "ok", "limit": 200, "truncated?": False, "watermark": 75361,
       "system-time": "2026-11-24T17:05:58Z",
       "counts": [{"record-kind": "assessment", "count": 4},
                  {"record-kind": "attestation", "count": 37767},
                  {"record-kind": "clusion", "type-revision": ["benefit-line", 1], "count": 75},
                  {"record-kind": "clusion", "type-revision": ["workplan/item", 1], "count": 733},
                  {"record-kind": "clusion", "type-revision": ["workplan/serves", 1], "count": 416},
                  {"record-kind": "clusion", "type-revision": ["workplan/serves", 2], "count": 416},
                  {"record-kind": "clusion", "type-revision": ["workplan/mention", 2], "count": 13854},
                  {"record-kind": "clusion", "type-revision": ["giraffe/legacy-reading", 1], "count": 438},
                  {"record-kind": "external-reference", "count": 9865}]}
REG = """(clusion-type :benefit-line 1 [] [:benefit/line])
   (clusion-type :workplan/item 1 [] [:item/id])
   (clusion-type :workplan/serves 1
                 [{:role :item}] [])
   (clusion-type :workplan/serves 2 [] [])
   (clusion-type :workplan/mention 2 [] [])
   (clusion-type :giraffe/legacy-reading 1 [] [])
   (assoc (clusion-type :code-definition 1 [] [:x]) :y 1)
   (clusion-type :doc-entry 1 [] [])"""


class Census(unittest.TestCase):
    def s(self, raw=RAW, reg=REG):
        return S.summarise(raw, S.declared_types(reg), "T", exists=lambda p: True)

    def test_declarations_parsed_including_wrapped_and_multiline(self):
        d = S.declared_types(REG)
        self.assertIn(("code-definition", 1), d)
        self.assertIn(("workplan/serves", 1), d)
        self.assertEqual(len(d), 8)

    def test_counts_reach_the_plain_words_list(self):
        st = {x["what"]: x["count"] for x in self.s()["stored"]}
        self.assertEqual((st["work items"], st["benefit lines"], st["item serves benefit links"],
                          st["attestations"], st["external references"]), (733, 75, 416, 37767, 9865))

    def test_declared_but_empty_types_listed(self):
        self.assertEqual(self.s()["declared-empty"], ["code-definition 1", "doc-entry 1"])

    def test_populated_type_is_not_listed_empty(self):
        self.assertNotIn("benefit-line 1", self.s()["declared-empty"])

    def test_type_in_census_but_not_declared_is_flagged(self):
        raw = dict(RAW, counts=RAW["counts"] + [{"record-kind": "clusion", "type-revision": ["ghost", 1], "count": 2}])
        self.assertEqual(self.s(raw)["undeclared-in-census"], ["ghost 1"])

    def test_truncated_census_is_not_ok(self):
        self.assertEqual(self.s(dict(RAW, **{"truncated?": True}))["status"], "truncated")

    def test_keyword_status_from_edn_counts_as_ok(self):
        self.assertEqual(self.s(dict(RAW, status=":ok"))["status"], "ok")

    def test_failed_census_status_is_not_ok(self):
        self.assertNotEqual(self.s(dict(RAW, status="error"))["status"], "ok")

    def test_unknown_count_is_none_not_zero(self):
        p = {x["what"]: x["count"] for x in self.s()["not-yet-closed"]}
        self.assertIsNone(p["code hyperedges with absolute paths"])
        self.assertEqual(p["Giraffe legacy readings and closure claims"], 438)

    def test_r1_needs_without_a_type_are_marked_not_stored(self):
        n = {x["need"]: x for x in self.s()["r1-needs"]}
        reading = [k for k in n if k.startswith("benefit and capability readings")][0]
        self.assertFalse(n[reading]["stored"])
        self.assertTrue(n["benefit lines"]["stored"])
        self.assertEqual(n["benefit lines"]["count"], 75)

    def test_need_whose_type_is_undeclared_is_not_stored(self):
        n = {x["need"]: x for x in self.s(reg="(clusion-type :workplan/item 1 [] [])")["r1-needs"]}
        self.assertFalse(n["benefit lines"]["stored"])

    def test_unreachable_futon1b_gives_typed_absence_and_keeps_previous(self):
        import tempfile, json
        d = tempfile.mkdtemp(); out = os.path.join(d, "c.json")
        json.dump({"status": "ok", "stored": [], "read-at": "earlier"}, open(out, "w"))
        orig = S.fetch_census
        S.fetch_census = lambda: (_ for _ in ()).throw(OSError("refused"))
        try:
            self.assertEqual(S.main(out), 1)
        finally:
            S.fetch_census = orig
        r = json.load(open(out))
        self.assertEqual((r["status"], r["previous"]["read-at"]), ("unreachable", "earlier"))


if __name__ == "__main__":
    unittest.main()
