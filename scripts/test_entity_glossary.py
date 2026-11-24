#!/usr/bin/env python3
"""Planted-case tests for entity_glossary (acceptance from the requisition).

Drives the REAL build() code over fixture files; only the network layer
(store_post for arxana point reads, probe for grounding) is faked, so a mutant
in eg's seed/store/conflict code fails these tests. Mutants run against the
delivery are listed in the bell.

  1. a rule-only slug (mojira) appears in the glossary        -> rules_slugs_forms in seeds
  2. a seed not in the store is marked "not in store"          -> store_has / stored flag
  3. two slugs sharing a form are flagged possible-duplicate   -> form_index conflicts
  4. a form index never maps one form to two slugs silently    -> conflicts listed, None entry
"""
import json, os, sys, tempfile, unittest
from unittest import mock
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import entity_glossary as eg

D = tempfile.mkdtemp()
lex = [{"entity": "alpha", "name": "Alpha", "aka": "the alpha thing",
        "status": "exists", "what": "w", "where": "", "relations": "", "since": ""},
       {"entity": "beta", "name": "Beta", "aka": "the alpha thing",
        "status": "exists", "what": "w", "where": "", "relations": "", "since": ""}]
LP = os.path.join(D, "all.json"); json.dump(lex, open(LP, "w"))
SP = os.path.join(D, "survey.md")
open(SP, "w").write("| Ghost / `ghost-entity` **(new)** | x | y |\n")
RP = os.path.join(D, "rules.edn")
open(RP, "w").write('{:rules\n [{:entity/slug "mojira" :forms [{:form/text "Mojira" :enabled? true}]}]}\n')


def fake_store(store_yes):
    """arxana point-read fake: entities in store_yes are :ok, others :missing."""
    def post(payload):
        ids = payload.get("record-ids") or []
        yes = [i for i in ids if any(i == eg.entity_id(x) for x in store_yes)]
        no = [i for i in ids if i not in yes]
        parts = ["{:status :ok, :truncated? false, :results ["]
        parts += ['{:status :ok, :record-id "%s", :record {:id "%s" :producer "fixture"}}' % (i, i) for i in yes]
        parts += ['{:status :missing, :record-id "%s"}' % i for i in no]
        parts.append("]}")
        return "".join(parts)
    return post


def build_with(store_yes):
    with mock.patch.object(eg, "store_post", fake_store(store_yes)), \
         mock.patch.object(eg, "probe", lambda ep: True), \
         mock.patch.object(eg, "vocab_compare", lambda ents: {}):
        return eg.build(LP, SP, RP)


class T(unittest.TestCase):
    def test_1_rule_only_slug_appears(self):
        g = build_with(["alpha", "mojira"])
        slugs = [e["slug"] for e in g["entities"]]
        self.assertIn("mojira", slugs, "rule-only slug missing from glossary")
        moj = next(e for e in g["entities"] if e["slug"] == "mojira")
        self.assertIn("backlink-rules", moj["producers"])
        self.assertIn("Mojira", moj["forms"])

    def test_2_not_in_store_marked_not_dropped(self):
        g = build_with(["alpha"])
        slugs = {e["slug"]: e for e in g["entities"]}
        self.assertIn("ghost-entity", slugs, "absent seed dropped instead of marked")
        self.assertIn("beta", slugs)
        self.assertFalse(slugs["ghost-entity"]["stored"])
        self.assertFalse(slugs["beta"]["stored"])
        self.assertTrue(slugs["alpha"]["stored"])

    def test_3_shared_form_flagged_possible_duplicate(self):
        g = build_with(["alpha", "beta"])
        forms = {c["form"] for c in g["possible-duplicates"]}
        self.assertIn("the alpha thing", forms)
        dup = next(c for c in g["possible-duplicates"] if c["form"] == "the alpha thing")
        self.assertEqual(set(dup["slugs"]), {"alpha", "beta"})

    def test_4_form_index_conflict_never_silent(self):
        g = build_with(["alpha", "beta"])
        self.assertIn("the alpha thing", g["forms"], "shared form missing from index")
        self.assertIsNone(g["forms"]["the alpha thing"],
                          "conflicting form silently mapped to one slug")
        self.assertTrue(any(c["form"] == "the alpha thing" for c in g["form-conflicts"]))

    def test_5_grounding_classes_do_not_call_unprobed_a_gap(self):
        """claude-14 review: zero probes (no code files / budget out) is 'unprobed',
        not 'coverage-gap'; mixed hits are 'partial'; all misses are 'coverage-gap'."""
        root = tempfile.mkdtemp()
        os.makedirs(os.path.join(root, "src"), exist_ok=True)
        for n in ("a", "b"):
            open(os.path.join(root, "src", n + ".clj"), "w").write("(ns fx.%s)\n" % n)
        os.makedirs(os.path.join(root, "docs"), exist_ok=True)
        open(os.path.join(root, "docs", "x.md"), "w").write("# x\n")
        labels = [(root, "fx-d")]
        with mock.patch.object(eg, "CODE", root):
            def run(where, hit):
                with mock.patch.object(eg, "probe", hit):
                    return eg.grounding(where, labels, {"n": 0, "t0": __import__("time").time()})[0]
            self.assertEqual(run("docs/x.md", lambda ep: False), "unprobed")
            self.assertEqual(run("src/a.clj", lambda ep: False), "coverage-gap")
            self.assertEqual(run("src/a.clj, src/b.clj", lambda ep: ep.endswith("fx.a")), "partial")
            self.assertEqual(run("src/a.clj", lambda ep: True), "grounded")
            self.assertEqual(run("nowhere/zz.clj", lambda ep: True), "notional")

    def test_6_glossed_form_meets_bare_glyph(self):
        """claude-14 review: rule slug 象 and lexicon name '象 (elephant)' are a possible duplicate."""
        lex2 = [{"entity": "xiang-elephant", "name": "象 (elephant)", "aka": "xiang",
                 "status": "exists", "what": "w", "where": "", "relations": "", "since": ""}]
        lp2 = os.path.join(D, "all2.json"); json.dump(lex2, open(lp2, "w"))
        rp2 = os.path.join(D, "rules2.edn")
        open(rp2, "w").write('{:rules\n [{:entity/slug "象" :forms [{:form/text "象" :enabled? true}]}]}\n')
        with mock.patch.object(eg, "store_post", fake_store(["xiang-elephant", "象"])), \
             mock.patch.object(eg, "probe", lambda ep: True), \
             mock.patch.object(eg, "vocab_compare", lambda ents: {}):
            g = eg.build(lp2, SP, rp2)
        self.assertTrue(any(set(d["slugs"]) == {"xiang-elephant", "象"} for d in g["possible-duplicates"]))

    def test_7_single_attestation_is_read(self):
        """claude-14 review: the LAST (here the only) record in a records-by-ids
        response is followed by ']}' and must still be parsed; loader keys
        (:name :what) are read, and stored content wins over the file prefill."""
        sid = eg.entity_id("alpha")
        aid = "arxana:attestation:sha256:aa"
        def post(payload):
            q = payload["query/type"][0]
            if q == "attestations":
                return '{:status :ok, :total 1, :attestation-ids ["%s"]}' % aid
            ids = payload.get("record-ids") or []
            if ids == [aid]:
                return ('{:status :ok, :truncated? false, :results [{:status :ok, :record-id "%s", '
                        ':record {:id "%s", :producer "claude-6/lexicon", :content {:name "Alpha (stored)", '
                        ':what "stored what"}, :subject-clusion-id "%s"}}]}' % (aid, aid, sid))
            return fake_store(["alpha", "beta", "mojira"])(payload)
        with mock.patch.object(eg, "store_post", post), \
             mock.patch.object(eg, "probe", lambda ep: True), \
             mock.patch.object(eg, "vocab_compare", lambda ents: {}):
            g = eg.build(LP, SP, RP)
        a = next(e for e in g["entities"] if e["slug"] == "alpha")
        self.assertTrue(a["store-attested"])
        self.assertIn("claude-6/lexicon", a["producers"])
        self.assertEqual(a["what"], "stored what")


if __name__ == "__main__":
    unittest.main(verbosity=2)
