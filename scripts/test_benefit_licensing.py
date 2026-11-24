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
        self.docs = {"app": {"path": self.path, "sha256": hashlib.sha256(DOC_TEXT.encode()).hexdigest(),
                             "audience": "external"}}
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
        r = self.lic(card=dict(self.CARD, state="WITNESS"), giraffe={"m-open-thing": "started"})
        self.assertEqual(r["verdict"], "untested-state")


class FalseFail(Base):
    """Evidence that must license: each case sits on a check's boundary from the passing side."""

    def test_b06_rolling_out_software_licenses(self):
        # B06 as written in seed.edn 2026-11-24; quote from the application (not sensitive, Joe 2026-11-24)
        card = {"id": "B06", "state": "PROMISED", "title": "Triangle Cubed's portfolio runs the software",
                "statement": "Triangle Cubed's portfolio organisations can run the software across their teams.",
                "beneficiary": "Triangle Cubed portfolio organisations",
                "gain": "run the software across their teams", "sources": []}
        text = "We have a strong enthusiasm for rolling out this software across the TC portfolio of companies.\n"
        open(self.path, "w").write(text)
        docs = {"app": {"path": self.path, "sha256": hashlib.sha256(text.encode()).hexdigest(), "audience": "external"}}
        rec = dict(self.good, benefit="B06",
                   quote="a strong enthusiasm for rolling out this software across the TC portfolio of companies",
                   names=["portfolio", "software"])
        r = L.license_card(card, [rec], docs, {}, set())
        self.assertEqual((r["licensed"], r["verdict"]), ("PROMISED", "verified"), r["claims"])

    def test_dated_claim_in_any_date_form_licenses(self):
        self.assertTrue(L.check_claim(CARD, dict(self.good, date="24 Nov 2026"), self.docs)[0])

    def test_declared_document_with_home_relative_path_resolves(self):
        old = os.environ.get("HOME")
        os.environ["HOME"] = self.d
        try:
            docs = {"app": dict(self.docs["app"], path="~/doc.md")}
            self.assertTrue(L.check_claim(CARD, self.good, docs)[0])
        finally:
            os.environ["HOME"] = old

    def test_pinned_copy_at_new_path_with_same_sha_licenses(self):
        new = os.path.join(self.d, "moved.md")
        os.rename(self.path, new)
        docs = {"app": dict(self.docs["app"], path=new)}
        self.assertTrue(L.check_claim(CARD, self.good, docs)[0])

    def test_quote_with_extra_internal_spaces_licenses(self):
        q = self.good["quote"].replace(" ", "   ")
        self.assertTrue(L.check_claim(CARD, dict(self.good, quote=q), self.docs)[0])

    def test_single_named_word_licenses(self):
        self.assertTrue(L.check_claim(CARD, dict(self.good, names=["retain"]), self.docs)[0])

    def test_named_word_matches_quote_case_insensitively(self):
        self.assertTrue(L.check_claim(CARD, dict(self.good, names=["peeragogy", "RETAIN"]), self.docs)[0])

    def test_named_word_found_only_in_gain_or_beneficiary_counts_as_in_card(self):
        card = dict(CARD, title="Peer learners", statement="Members of a peer-learning community.")
        self.assertTrue(L.check_claim(card, self.good, self.docs)[0])

    def test_gain_phrase_with_surrounding_spaces_is_present(self):
        self.assertTrue(L.check_claim(dict(CARD, gain="  retain reusable strategies "), self.good, self.docs)[0])

    def test_claim_filed_under_this_card_licenses_among_others(self):
        r = self.lic(recs=[dict(self.good, benefit="B01"), self.good])
        self.assertEqual(r["licensed"], "PROMISED")

    def test_rejecting_another_cards_link_does_not_block(self):
        card = dict(CARD, state="PENDING", sources=["M-open-thing"])
        r = self.lic(card=card, recs=[], giraffe={"m-open-thing": "started"}, rejected=[("B01", "m-open-thing")])
        self.assertEqual(r["licensed"], "PENDING")

    def test_every_open_state_group_licenses(self):
        card = dict(CARD, state="PENDING", sources=["M-open-thing"])
        for st in ("unstarted", "started", "backlog", "none"):
            self.assertEqual(self.lic(card=card, recs=[], giraffe={"m-open-thing": st})["licensed"], "PENDING", st)

    def test_pending_with_claim_stays_pending(self):
        card = dict(CARD, state="PENDING", sources=["M-open-thing"])
        r = self.lic(card=card, giraffe={"m-open-thing": "started"})
        self.assertEqual((r["licensed"], r["verdict"]), ("PENDING", "verified"))


class FalsePassExtra(Base):
    def test_non_claim_record_refused(self):
        ok, why = L.check_claim(CARD, dict(self.good, kind="note"), self.docs)
        self.assertFalse(ok); self.assertIn("not a claim", why)

    def test_undeclared_document_refused(self):
        ok, why = L.check_claim(CARD, dict(self.good, doc="elsewhere"), self.docs)
        self.assertFalse(ok); self.assertIn("not declared", why)

    def test_empty_quote_refused(self):
        ok, why = L.check_claim(CARD, dict(self.good, quote="   "), self.docs)
        self.assertFalse(ok); self.assertIn("empty quote", why)

    def test_claim_only_with_closed_item_is_not_pending(self):
        card = dict(CARD, state="PENDING", sources=["M-open-thing"])
        self.assertEqual(self.lic(card=card, giraffe={"m-open-thing": "cancelled"})["licensed"], "PROMISED")


class Contest(unittest.TestCase):
    C = {"id": "C1", "card": "B14", "target": {"kind": "claim", "doc": "application"}, "against": "fail",
         "contested-by": "claude-5", "date": "2026-11-24", "argument": "trialling implies retention"}
    S = {"by": "document-search", "modality": "document-check", "method": "terms over pin 50fe57bb",
         "outcome": "upheld", "reason": "no retention sentence", "date": "2026-11-24"}

    def test_open_contest_is_contested(self):
        self.assertEqual(L.check_contest(self.C), (True, "contested"))

    def test_settlement_by_different_modality_and_party_is_settled(self):
        self.assertEqual(L.check_contest(dict(self.C, settlement=self.S)), (True, "settled: upheld"))

    def test_settlement_by_rereading_refused(self):
        for m in ("reading", "second-reading", "review"):
            ok, why = L.check_contest(dict(self.C, settlement=dict(self.S, modality=m)))
            self.assertFalse(ok); self.assertIn("not a change of modality", why)

    def test_settlement_by_contester_refused(self):
        ok, why = L.check_contest(dict(self.C, settlement=dict(self.S, by="claude-5")))
        self.assertFalse(ok); self.assertIn("by the contester", why)

    def test_contest_without_argument_refused(self):
        self.assertFalse(L.check_contest(dict(self.C, argument=" "))[0])

    def test_contest_attaches_to_its_line(self):
        res = L.attach_contests([{"id": "B14"}, {"id": "B06"}], [dict(self.C, settlement=self.S)])
        self.assertEqual(res[0]["contests"][0]["status"], "settled: upheld")
        self.assertNotIn("contests", res[1])


# Shapes of real POST /api/alpha/test-registry/check answers, trimmed (captured 2026-11-24 from
# :7070 for a current warrant, a superseded one, and an unknown id). RED follows the refusal in
# test_registry.clj check-record! (:not-a-warrant) - no red warrant was at hand to capture.
# The warranted test file a receipt names; its declared subject (name + docstring) is what the
# reader's named words are checked against (claude-14, 2026-11-24).
TEST_FILE = ('''class Handbook:
    def test_peer_learners_retain_reusable_strategies(self):
        """Peeragogy members keep strategies from one sprint to the next."""


def test_trace_handoffs_between_people_and_agents():
    """Each commit records who dispatched the work, so a group can follow the chain."""


def test_census_counts_types():
    """Counts every declared type in the store."""
''')
TEST_SHA = hashlib.sha256(TEST_FILE.encode()).hexdigest()
VALID = {"warrant?": True, "record": {"warrant?": True, "ran-at": "2026-11-24T17:00:52.105145700Z",
         "command": ["/x/python", "-m", "pytest", "scripts/test_cap.py"],
         "test-files": {"scripts/test_cap.py": TEST_SHA}}}
TRAILER = ("commit 140e48272\n\n    substrate-2 census header\n\n    Agent-Id: claude-5\n"
           "    Dispatched-By: claude-14/4c3508ce\n")
B11 = {"id": "B11", "state": "CAPABILITY", "title": "Trace handoffs",
       "statement": "A group can trace handoffs between people and agents across a piece of work.",
       "beneficiary": "groups coordinating people and agents", "gain": "trace handoffs between people and agents",
       "sources": []}
STALE = {"record/type": "test-registry/refusal", "warrant?": False, "reason": "stale-sha"}
MISSING = {"record/type": "test-registry/refusal", "warrant?": False, "reason": "missing-entry"}
RED = {"record/type": "test-registry/refusal", "warrant?": False, "reason": "not-a-warrant"}


class Capability(Base):
    CARD = dict(CARD, state="CAPABILITY", sources=["M-open-thing"])

    def setUp(self):
        super().setUp()
        self.rcpt = dict(
            self.good, kind="receipt", names=["Peeragogy", "retain"],
            **{"operates-on": "the Peeragogy handbook sprint log, 2026-11", "warrant": "test-registry-abc",
               "repo-root": self.d, "test": "scripts/test_cap.py::Handbook.test_peer_learners_retain_reusable_strategies"})
        os.makedirs(os.path.join(self.d, "scripts"), exist_ok=True)
        open(os.path.join(self.d, "scripts", "test_cap.py"), "w").write(TEST_FILE)
        tpath = os.path.join(self.d, "trailer.txt")
        open(tpath, "w").write(TRAILER)
        self.docs["log"] = {"path": tpath, "sha256": hashlib.sha256(TRAILER.encode()).hexdigest(), "audience": "internal"}
        self.trailer = {"benefit": "B11", "kind": "receipt", "doc": "log", "date": "2026-11-24", "reader": "t",
                        "quote": "Dispatched-By: claude-14/4c3508ce", "names": ["trace handoffs"],
                        "operates-on": "futon3c commit 140e48272", "warrant": "test-registry-abc",
                        "repo-root": self.d, "test": "scripts/test_cap.py::test_trace_handoffs_between_people_and_agents"}

    def lic_w(self, answer, recs=None, giraffe=None, card=None):
        return L.license_card(card or self.CARD, [self.rcpt] if recs is None else recs, self.docs,
                              giraffe or {}, set(), warrants=lambda e, r: answer)

    def test_receipt_with_valid_warrant_licenses_capability(self):
        r = self.lic_w(VALID)
        self.assertEqual((r["licensed"], r["verdict"]), ("CAPABILITY", "verified"), r["receipts"])

    def test_red_stale_missing_or_unreachable_warrant_does_not_license(self):
        for ans in (RED, STALE, MISSING, {"warrant?": False, "reason": "registry-unreachable"}, {}):
            r = self.lic_w(ans)
            self.assertIsNone(r["licensed"], ans)
            self.assertEqual(r["evidence"][0]["failed-check"], "warrant-valid-now")

    def test_old_but_valid_warrant_still_licenses_and_reports_age(self):
        old = {"warrant?": True, "record": dict(VALID["record"], **{"ran-at": "2025-01-01T00:00:00Z"})}
        r = self.lic_w(old)
        self.assertEqual(r["licensed"], "CAPABILITY")
        self.assertGreater(r["evidence"][0]["warrant-age-days"], 300)

    def test_receipt_without_warrant_refused(self):
        for k in ("warrant", "repo-root"):
            v = L.check_receipt(self.CARD, dict(self.rcpt, **{k: ""}), self.docs, lambda e, r: VALID)
            self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "warrant-named")

    def test_receipt_not_saying_what_it_operated_on_refused(self):
        v = L.check_receipt(self.CARD, dict(self.rcpt, **{"operates-on": "  "}), self.docs, lambda e, r: VALID)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "receipt-own-work")

    def test_any_description_of_own_work_suffices(self):
        v = L.check_receipt(self.CARD, dict(self.rcpt, **{"operates-on": "futon3c"}), self.docs, lambda e, r: VALID)
        self.assertTrue(v[0])

    def test_claim_record_is_not_a_receipt(self):
        v = L.check_receipt(self.CARD, self.good, self.docs, lambda e, r: VALID)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "receipt-kind")

    def test_receipt_record_licenses_through_its_own_kind(self):
        self.assertTrue(L.check_receipt(self.CARD, self.rcpt, self.docs, lambda e, r: VALID)[0])

    def test_receipt_with_broken_pin_refused_even_with_valid_warrant(self):
        open(self.path, "a").write("edited\n")
        v = L.check_receipt(self.CARD, self.rcpt, self.docs, lambda e, r: VALID)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "pin-sha")

    def test_receipt_naming_only_the_beneficiary_refused(self):
        v = L.check_receipt(self.CARD, dict(self.rcpt, names=["Peeragogy"]), self.docs, lambda e, r: VALID)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "names-gain")

    # Machine receipts (claude-14, 2026-11-24): gain words come from the warranted test's subject.
    def test_trailer_receipt_with_test_naming_trace_handoffs_licenses(self):
        """False-fail: a commit trailer has no prose; the test's subject names the gain."""
        v = L.check_receipt(B11, self.trailer, self.docs, lambda e, r: VALID)
        self.assertTrue(v[0], v[1])
        self.assertEqual(v.details["gain-words"], ["trace handoffs"])

    def test_trailer_receipt_with_test_naming_something_else_refused(self):
        """False-pass: the trailer is genuine and the warrant holds, but the test is about something else."""
        v = L.check_receipt(B11, dict(self.trailer, test="scripts/test_cap.py::test_census_counts_types"),
                            self.docs, lambda e, r: VALID)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "names-in-test-subject")

    def test_gain_words_in_the_artifact_but_not_the_test_refused(self):
        """The artifact cannot supply the gain words: they must be in the test subject."""
        v = L.check_receipt(self.CARD, dict(self.rcpt, test="scripts/test_cap.py::test_census_counts_types"),
                            self.docs, lambda e, r: VALID)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "names-in-test-subject")

    def test_trailer_alone_without_a_test_refused(self):
        v = L.check_receipt(B11, dict(self.trailer, test=""), self.docs, lambda e, r: VALID)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "test-named")

    def test_named_test_in_a_file_the_warrant_does_not_cover_refused(self):
        other = {"warrant?": True, "record": dict(VALID["record"], **{"test-files": {"scripts/test_other.py": TEST_SHA}})}
        v = L.check_receipt(B11, self.trailer, self.docs, lambda e, r: other)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "test-in-warrant")

    def test_test_file_edited_since_the_warrant_refused(self):
        open(os.path.join(self.d, "scripts", "test_cap.py"), "a").write("\n# edited\n")
        v = L.check_receipt(B11, self.trailer, self.docs, lambda e, r: VALID)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "test-in-warrant")

    def test_named_test_that_does_not_exist_refused(self):
        v = L.check_receipt(B11, dict(self.trailer, test="scripts/test_cap.py::test_nothing"), self.docs, lambda e, r: VALID)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "test-in-warrant")

    def test_method_in_a_class_is_found_through_the_class(self):
        v = L.check_receipt(self.CARD, self.rcpt, self.docs, lambda e, r: VALID)
        self.assertTrue(v[0], v[1])
        self.assertIn("Peeragogy members keep strategies", v.details["test-subject"])

    def test_failed_receipt_with_open_item_is_pending_not_capability(self):
        r = self.lic_w(RED, giraffe={"m-open-thing": "started"})
        self.assertEqual((r["licensed"], r["verdict"]), ("PENDING", "downgrade"))

    def test_receipt_with_closed_item_is_capability(self):
        r = self.lic_w(VALID, giraffe={"m-open-thing": "completed"})
        self.assertEqual((r["licensed"], r["link"]), ("CAPABILITY", None))

    def test_valid_receipt_with_open_item_is_capability_not_pending(self):
        r = self.lic_w(VALID, giraffe={"m-open-thing": "started"})
        self.assertEqual((r["licensed"], r["verdict"]), ("CAPABILITY", "verified"))

    def test_details_carry_what_where_which_warrant_and_freshness(self):
        d = self.lic_w(VALID)["evidence"][0]
        for k in ("doc", "path", "sha256", "quote", "names", "gain-words", "reader", "date", "age-days",
                  "operates-on", "warrant", "warrant-valid-now", "warrant-ran-at", "warrant-age-days",
                  "test", "test-subject", "test-file-sha256", "test-file-warranted-sha256"):
            self.assertIn(k, d)
        self.assertEqual(d["gain-words"], ["retain"])

    def test_every_failure_names_its_check(self):
        v = L.check_claim(CARD, dict(self.good, quote="nowhere"), self.docs)
        self.assertEqual(v.details["failed-check"], "quote-in-doc")
        v = L.check_open_work(self.CARD, "M-x", {}, set())
        self.assertEqual(v.details["failed-check"], "item-in-giraffe")

    def test_unreachable_registry_is_typed_absence(self):
        a = L.registry_check("test-registry-abc", "/r", timeout=2, base="http://127.0.0.1:9")
        self.assertEqual((a["warrant?"], a["reason"]), (False, "registry-unreachable"))



class AudienceAndStems(Base):
    """Strength-model answers 1 and 2 (claude-14, 2026-11-24): audience declared at pin time;
    named words match as whole words on a light stem, everywhere."""

    def test_document_without_audience_refused(self):
        for aud in (None, "", "public"):
            docs = {"app": dict(self.docs["app"], audience=aud)}
            v = L.check_claim(CARD, self.good, docs)
            self.assertFalse(v[0], aud); self.assertEqual(v.details["failed-check"], "doc-audience")

    def test_internal_audience_still_licenses_and_is_reported(self):
        docs = {"app": dict(self.docs["app"], audience="internal")}
        v = L.check_claim(CARD, self.good, docs)
        self.assertTrue(v[0], v[1]); self.assertEqual(v.details["audience"], "internal")

    def test_substring_inside_another_word_does_not_match(self):
        """'tain' and 'gy' occur inside 'retain' and 'Peeragogy' but are not whole words."""
        card = dict(CARD, gain="retain reusable strategies tain")
        v = L.check_claim(card, dict(self.good, names=["tain"]), self.docs)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "names-in-quote")

    def test_named_word_found_only_as_part_of_a_longer_card_word_refused(self):
        """'able' is in the quote but in the card only inside 'reusable': not a whole word there."""
        text = DOC_TEXT + "Members are able to join.\n"
        open(self.path, "w").write(text)
        docs = {"app": dict(self.docs["app"], sha256=hashlib.sha256(text.encode()).hexdigest())}
        v = L.check_claim(CARD, dict(self.good, quote="Members are able to join.", names=["able"]), docs)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "names-in-card")

    def test_inflected_forms_meet_on_the_stem(self):
        """B15-shaped: 'verifiable' named, card says 'verifiably'; 'shared' named, gain says 'share'."""
        text = "Every role leaves verifiable evidence that is shared.\n"
        open(self.path, "w").write(text)
        docs = {"app": dict(self.docs["app"], sha256=hashlib.sha256(text.encode()).hexdigest())}
        card = dict(CARD, title="Work is verifiably recorded", statement="Each role's work is verifiably recorded.",
                    gain="share verifiably recorded work")
        v = L.check_claim(card, dict(self.good, quote=text.strip(), names=["verifiable", "shared", "role"]), docs)
        self.assertTrue(v[0], v[1])
        self.assertEqual(v.details["gain-words"], ["verifiable", "shared"])

    def test_stems_used_by_the_rule(self):
        for a, b in (("share", "shared"), ("share", "sharing"), ("verify", "verifiably"), ("verified", "verifiable"),
                     ("learned", "learn"), ("strategies", "strategy")):
            self.assertEqual(L.stem(a), L.stem(b), (a, b))
        self.assertNotEqual(L.stem("able"), L.stem("reusable"))
        self.assertTrue(L.phrase_in("learned from", "what was learn from the group"))
        self.assertFalse(L.phrase_in("learned from", "learned something from"))


# Each named check, with its false-pass (must not license) and false-fail (must license) cases.
CASES = {
    "claim-kind": (["FalsePassExtra.test_non_claim_record_refused"], ["Promised.test_good_claim_licenses_promised"]),
    "claim-dated": (["Promised.test_undated_claim_refused"], ["FalseFail.test_dated_claim_in_any_date_form_licenses"]),
    "doc-audience": (["AudienceAndStems.test_document_without_audience_refused"], ["AudienceAndStems.test_internal_audience_still_licenses_and_is_reported"]),
    "names-whole-word-stem": (["AudienceAndStems.test_substring_inside_another_word_does_not_match", "AudienceAndStems.test_named_word_found_only_as_part_of_a_longer_card_word_refused"], ["AudienceAndStems.test_inflected_forms_meet_on_the_stem"]),
    "doc-declared": (["FalsePassExtra.test_undeclared_document_refused"], ["FalseFail.test_declared_document_with_home_relative_path_resolves"]),
    "pin-exists": (["Promised.test_missing_document_refused"], ["FalseFail.test_pinned_copy_at_new_path_with_same_sha_licenses"]),
    "pin-sha": (["Promised.test_pin_mismatch_refused"], ["FalseFail.test_pinned_copy_at_new_path_with_same_sha_licenses"]),
    "quote-nonempty": (["FalsePassExtra.test_empty_quote_refused"], ["FalseFail.test_quote_with_extra_internal_spaces_licenses"]),
    "quote-in-doc": (["Promised.test_quote_not_in_document_refused"], ["Promised.test_quote_across_line_breaks_still_found", "FalseFail.test_quote_with_extra_internal_spaces_licenses"]),
    "names-nonempty": (["Promised.test_claim_with_no_named_words_refused"], ["FalseFail.test_single_named_word_licenses"]),
    "names-in-quote": (["Promised.test_named_word_absent_from_quote_refused"], ["FalseFail.test_named_word_matches_quote_case_insensitively"]),
    "names-in-card": (["Promised.test_every_named_word_must_be_in_the_card", "Promised.test_quote_that_does_not_name_the_benefit_refused"], ["FalseFail.test_named_word_found_only_in_gain_or_beneficiary_counts_as_in_card"]),
    "gain-present": (["Promised.test_card_without_gain_cannot_license"], ["FalseFail.test_gain_phrase_with_surrounding_spaces_is_present"]),
    "names-gain": (["Promised.test_names_only_beneficiary_or_setting_refused", "Promised.test_setting_word_in_statement_but_not_beneficiary_refused"], ["Promised.test_one_gain_word_beside_beneficiary_words_passes", "FalseFail.test_b06_rolling_out_software_licenses"]),
    "claim-for-this-card": (["Promised.test_claim_for_another_benefit_does_not_count"], ["FalseFail.test_claim_filed_under_this_card_licenses_among_others"]),
    "link-not-rejected": (["Pending.test_rejected_link_does_not_license"], ["FalseFail.test_rejecting_another_cards_link_does_not_block"]),
    "item-in-giraffe": (["Pending.test_item_absent_from_giraffe_does_not_license"], ["Pending.test_item_id_case_insensitive"]),
    "item-open": (["Pending.test_closed_item_does_not_license_pending"], ["FalseFail.test_every_open_state_group_licenses"]),
    "pending-over-promised": (["FalsePassExtra.test_claim_only_with_closed_item_is_not_pending", "Pending.test_closed_item_with_claim_downgrades_to_promised"], ["FalseFail.test_pending_with_claim_stays_pending"]),
    "receipt-kind": (["Capability.test_claim_record_is_not_a_receipt"], ["Capability.test_receipt_record_licenses_through_its_own_kind"]),
    "receipt-own-work": (["Capability.test_receipt_not_saying_what_it_operated_on_refused"], ["Capability.test_any_description_of_own_work_suffices"]),
    "warrant-named": (["Capability.test_receipt_without_warrant_refused"], ["Capability.test_receipt_with_valid_warrant_licenses_capability"]),
    "test-named": (["Capability.test_trailer_alone_without_a_test_refused"], ["Capability.test_trailer_receipt_with_test_naming_trace_handoffs_licenses"]),
    "test-in-warrant": (["Capability.test_named_test_in_a_file_the_warrant_does_not_cover_refused", "Capability.test_test_file_edited_since_the_warrant_refused", "Capability.test_named_test_that_does_not_exist_refused"], ["Capability.test_method_in_a_class_is_found_through_the_class"]),
    "names-in-test-subject": (["Capability.test_trailer_receipt_with_test_naming_something_else_refused", "Capability.test_gain_words_in_the_artifact_but_not_the_test_refused"], ["Capability.test_trailer_receipt_with_test_naming_trace_handoffs_licenses"]),
    "warrant-valid-now": (["Capability.test_red_stale_missing_or_unreachable_warrant_does_not_license"], ["Capability.test_old_but_valid_warrant_still_licenses_and_reports_age"]),
    "capability-over-pending": (["Capability.test_failed_receipt_with_open_item_is_pending_not_capability"], ["Capability.test_receipt_with_closed_item_is_capability", "Capability.test_valid_receipt_with_open_item_is_capability_not_pending"]),
    "contest-settlement": (["Contest.test_settlement_by_rereading_refused", "Contest.test_settlement_by_contester_refused"], ["Contest.test_settlement_by_different_modality_and_party_is_settled"]),
}


class TwoSided(unittest.TestCase):
    def test_every_check_has_both_sides_and_the_named_tests_exist(self):
        self.assertEqual(set(CASES), set(L.CHECKS))
        for check, (fp, ff) in CASES.items():
            self.assertTrue(fp and ff, check)
            for name in fp + ff:
                cls, meth = name.split(".")
                self.assertTrue(hasattr(globals()[cls], meth), name)


if __name__ == "__main__":
    unittest.main()
