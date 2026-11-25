"""Planted cases for scripts/lexicon_vocab.py (claude-5, 2026-11-25)."""
import os, sys, unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import lexicon_vocab as V

ROWS = [
    {"entity": "hou-monkey", "name": "猴 (monkey)", "aka": "猴, operator-focus reader, 猴-1 (was zai-1)",
     "status": "exists", "what": "w", "where": "p"},
    {"entity": "mojira", "name": "Mojira", "aka": "蜴, M-mojira, live, futon4", "status": "partly", "what": "w", "where": "p"},
    {"entity": "agency", "name": "Agency", "aka": "the agency server, store", "status": "exists", "what": "w", "where": "p"},
]
GRAPH = [{"key": "agency", "level": "9", "live": "live"}]
PENDING = [
    {"id": "M-mojira", "pending": 1, "pending_label": "idea", "benefit": "b", "one_line": "x"},  # one word: ignored
    {"id": "M-turns-first", "pending": 2, "pending_label": "p", "benefit": "b", "one_line": "turns first"},
    {"id": "E-agency-server", "pending": 2, "pending_label": "p", "benefit": "b", "one_line": "y"},
]


class Vocab(unittest.TestCase):
    def setUp(self):
        self.v = V.build(ROWS, GRAPH, PENDING, "T")
        self.forms = {f["form"]: f["entity"] for f in self.v["forms"]}

    def test_new_lexicon_entities_present(self):
        self.assertIn("mojira", self.v["entities"])
        self.assertIn("hou-monkey", self.v["entities"])

    def test_glyph_forms_map_to_descriptive_slugs(self):
        self.assertEqual(self.forms["猴"], "hou-monkey")
        self.assertEqual(self.forms["蜴"], "mojira")

    def test_ordinary_word_and_repo_aliases_dropped(self):
        self.assertNotIn("live", self.forms)
        self.assertNotIn("futon4", self.forms)
        self.assertNotIn("store", self.forms)

    def test_level_from_graph_or_none(self):
        self.assertEqual(self.v["entities"]["agency"]["level"], 9)
        self.assertEqual(self.v["entities"]["agency"]["stage"], "known")
        self.assertIsNone(self.v["entities"]["mojira"]["level"])
        self.assertEqual(self.v["counts"]["no-graph-level"], ["hou-monkey", "mojira"])

    def test_folded_slug_keeps_old_owner(self):
        v = V.build(ROWS + [{"entity": "the-magnet", "name": "the magnet", "aka": "have→want magnet",
                             "status": "partly", "what": "w", "where": "p", "src": "outer"},
                            {"entity": "magnet", "name": "magnet", "aka": "", "status": "exists",
                             "what": "w", "where": "p", "src": "futon2"}], GRAPH, [], "T")
        forms = {f["form"]: f["entity"] for f in v["forms"]}
        self.assertEqual(forms["have→want magnet"], "magnet")
        self.assertNotIn("the-magnet", v["entities"])

    def test_source_order_decides_a_shared_form(self):
        rows = [{"entity": "b", "name": "shared thing", "aka": "", "status": "exists", "what": "", "where": "", "src": "outer"},
                {"entity": "a", "name": "shared thing", "aka": "", "status": "exists", "what": "", "where": "", "src": "futon3c"}]
        forms = {f["form"]: f["entity"] for f in V.build(rows, [], [], "T")["forms"]}
        self.assertEqual(forms["shared thing"], "a")

    def test_pending_entries_only_for_phrases_not_already_forms(self):
        pend = sorted(k for k in self.v["entities"] if k.startswith("pending:"))
        self.assertEqual(pend, ["pending:M-turns-first"])  # "agency server" is already a form of agency
        self.assertEqual(self.forms["turns first"], "pending:M-turns-first")

    def test_forms_longest_first(self):
        lens = [len(f["form"]) for f in self.v["forms"]]
        self.assertEqual(lens, sorted(lens, reverse=True))


if __name__ == "__main__":
    unittest.main()
