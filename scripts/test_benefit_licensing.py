"""Planted cases for the row-7 PROMISED and PENDING licensing tests (claude-5, 2026-11-24)."""
import hashlib, os, sys, tempfile, unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import benefit_licensing as L

CARD = {"id": "B99", "state": "PROMISED", "title": "Peer learners keep what they learn",
        "statement": "Members of a peer-learning community trial the tool and retain reusable strategies.",
        "beneficiary": "Peeragogy and other trialling communities",
        "gain": "retain reusable strategies", "sources": []}
DOC_TEXT = ("Intro.\nSerial early adopters in the Peeragogy project are also keen\n  to trial it.\n"
            "Peeragogy members say they retain reusable strategies across projects.\n"
            "Unrelated: the weather is mild today.\n")


class Base(unittest.TestCase):
    def setUp(self):
        self.d = tempfile.mkdtemp()
        self.path = os.path.join(self.d, "doc.md")
        open(self.path, "w").write(DOC_TEXT)
        self.docs = {"app": {"path": self.path, "sha256": hashlib.sha256(DOC_TEXT.encode()).hexdigest()}}
        self.good = {"benefit": "B99", "kind": "claim", "doc": "app", "date": "2026-11-23", "reader": "t",
                     "quote": "Peeragogy members say they retain reusable strategies across projects.",
                     "names": ["Peeragogy", "retain"]}
        self.who_only = dict(self.good, quote="Serial early adopters in the Peeragogy project are also keen to trial it.",
                             names=["Peeragogy", "trial"])

    def lic(self, card=CARD, recs=None, giraffe=None, rejected=()):
        return L.license_card(card, [self.good] if recs is None else recs, self.docs, giraffe or {}, set(rejected))


class Promised(Base):
    def test_good_claim_licenses_promised(self):
        r = self.lic()
        self.assertEqual((r["licensed"], r["verdict"]), ("PROMISED", "verified"))

    def test_quote_across_line_breaks_still_found(self):
        ok, why = L.check_claim(CARD, dict(self.who_only, names=["Peeragogy", "trial"]), self.docs)
        self.assertNotIn("not found", why)

    def test_names_only_beneficiary_or_setting_refused(self):
        # B14's case: "Peeragogy" and "trial" say who and where, not what is gained.
        # "trial" is in the statement, so only the gain phrase separates it.
        ok, why = L.check_claim(CARD, self.who_only, self.docs)
        self.assertFalse(ok); self.assertIn("no named word is in the card's gain", why)

    def test_setting_word_in_statement_but_not_beneficiary_refused(self):
        # the case the earlier beneficiary-exclusion heuristic passed by luck
        card = dict(CARD, beneficiary="a peer-learning community")
        ok, why = L.check_claim(card, dict(self.who_only, names=["trial"]), self.docs)
        self.assertFalse(ok); self.assertIn("no named word is in the card's gain", why)

    def test_card_without_gain_cannot_license(self):
        for gain in (None, "", "  "):
            ok, why = L.check_claim(dict(CARD, gain=gain), self.good, self.docs)
            self.assertFalse(ok); self.assertIn("no gain phrase", why)

    def test_one_gain_word_beside_beneficiary_words_passes(self):
        self.assertTrue(L.check_claim(CARD, self.good, self.docs)[0])

    def test_no_evidence_is_typed_absence_not_promised(self):
        r = self.lic(recs=[])
        self.assertEqual((r["licensed"], r["verdict"]), (None, "unlicensed"))

    def test_pin_mismatch_refused(self):
        open(self.path, "a").write("edited after pinning\n")
        ok, why = L.check_claim(CARD, self.good, self.docs)
        self.assertFalse(ok); self.assertIn("sha256", why)

    def test_missing_document_refused(self):
        os.remove(self.path)
        self.assertFalse(L.check_claim(CARD, self.good, self.docs)[0])

    def test_quote_not_in_document_refused(self):
        bad = dict(self.good, quote="Peeragogy members have adopted the software daily.")
        ok, why = L.check_claim(CARD, bad, self.docs)
        self.assertFalse(ok); self.assertIn("not found", why)

    def test_quote_that_does_not_name_the_benefit_refused(self):
        bad = dict(self.good, quote="Unrelated: the weather is mild today.", names=["weather"])
        ok, why = L.check_claim(CARD, bad, self.docs)
        self.assertFalse(ok); self.assertIn("does not name", why)

    def test_claim_with_no_named_words_refused(self):
        for names in ([], ["  "]):
            ok, why = L.check_claim(CARD, dict(self.good, names=names), self.docs)
            self.assertFalse(ok); self.assertIn("names no identifying words", why)

    def test_named_word_absent_from_quote_refused(self):
        ok, why = L.check_claim(CARD, dict(self.good, names=["Peeragogy", "keep"]), self.docs)
        self.assertFalse(ok); self.assertIn("not in the quote", why)

    def test_every_named_word_must_be_in_the_card(self):
        # "across" is in the quote but not in the card: one unmatched name fails the claim
        ok, why = L.check_claim(CARD, dict(self.good, names=["retain", "across"]), self.docs)
        self.assertFalse(ok); self.assertIn("not in the card", why)

    def test_undated_claim_refused(self):
        bad = dict(self.good, date="")
        self.assertFalse(L.check_claim(CARD, bad, self.docs)[0])

    def test_claim_for_another_benefit_does_not_count(self):
        r = self.lic(recs=[dict(self.good, benefit="B01")])
        self.assertIsNone(r["licensed"])


class Pending(Base):
    CARD = dict(CARD, state="PENDING", sources=["M-open-thing"])

    def test_open_item_licenses_pending(self):
        r = self.lic(card=self.CARD, giraffe={"m-open-thing": "started"})
        self.assertEqual((r["licensed"], r["verdict"], r["link"]), ("PENDING", "verified", "argued"))

    def test_accepted_link_is_recorded_as_accepted(self):
        r = L.license_card(self.CARD, [], self.docs, {"m-open-thing": "started"}, set(), {("B99", "m-open-thing")})
        self.assertEqual(r["link"], "accepted")

    def test_promised_line_has_no_link_status(self):
        self.assertIsNone(self.lic()["link"])

    def test_closed_item_does_not_license_pending(self):
        for closed in ("completed", "cancelled"):
            r = self.lic(card=self.CARD, recs=[], giraffe={"m-open-thing": closed})
            self.assertIsNone(r["licensed"], closed)

    def test_closed_item_with_claim_downgrades_to_promised(self):
        r = self.lic(card=self.CARD, giraffe={"m-open-thing": "completed"})
        self.assertEqual((r["licensed"], r["verdict"]), ("PROMISED", "downgrade"))

    def test_item_absent_from_giraffe_does_not_license(self):
        r = self.lic(card=self.CARD, recs=[], giraffe={})
        self.assertIsNone(r["licensed"])

    def test_rejected_link_does_not_license(self):
        r = self.lic(card=self.CARD, recs=[], giraffe={"m-open-thing": "started"},
                     rejected=[("B99", "m-open-thing")])
        self.assertIsNone(r["licensed"])

    def test_item_id_case_insensitive(self):
        r = self.lic(card=dict(self.CARD, sources=["M-Open-Thing"]), recs=[], giraffe={"m-open-thing": "unstarted"})
        self.assertEqual(r["licensed"], "PENDING")

    def test_higher_claimed_state_is_untested(self):
        r = self.lic(card=dict(self.CARD, state="CAPABILITY"), giraffe={"m-open-thing": "started"})
        self.assertEqual(r["verdict"], "untested-state")


if __name__ == "__main__":
    unittest.main()
