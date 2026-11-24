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

    def test_witness_claim_without_event_is_held_at_availability(self):
        r = self.lic(card=dict(self.CARD, state="WITNESS"), giraffe={"m-open-thing": "started"})
        self.assertEqual((r["licensed"], r["verdict"]), ("PENDING", "downgrade"))

    def test_unknown_state_is_untested(self):
        r = self.lic(card=dict(self.CARD, state="RETIRED"), giraffe={"m-open-thing": "started"})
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



EVENT_TEXT = ("Co-writing session, 2026-11-20. Present: Joe, Rob, Murch.\n"
              "Rob and Murch say they retain reusable strategies from the session.\n")


class Reach(Base):
    """WITNESS (:event) and REALISED (:outside-receipt), the reach axis."""
    W = dict(CARD, state="WITNESS")
    R = dict(CARD, state="REALISED")

    def setUp(self):
        super().setUp()
        self.ev_path = os.path.join(self.d, "event.md")
        open(self.ev_path, "w").write(EVENT_TEXT)
        self.docs["ev"] = {"path": self.ev_path, "sha256": hashlib.sha256(EVENT_TEXT.encode()).hexdigest(),
                           "audience": "internal"}
        self.event = {"benefit": "B99", "kind": "event", "doc": "ev", "date": "2026-11-20", "reader": "t",
                      "quote": "Rob and Murch say they retain reusable strategies from the session.",
                      "names": ["retain"], "participants": ["Joe", "Rob", "Murch"], "builders": ["Joe"]}
        self.orec = {"benefit": "B99", "kind": "outside-receipt", "doc": "ev", "date": "2026-11-20", "reader": "t",
                     "quote": "Rob and Murch say they retain reusable strategies from the session.",
                     "names": ["retain"], "outside-party": "Murch", "builders": ["Joe"]}

    def test_event_with_a_non_builder_present_licenses_witness(self):
        r = self.lic(card=self.W, recs=[self.event])
        self.assertEqual((r["licensed"], r["verdict"], r["axes"]["reach"]), ("WITNESS", "verified", "WITNESS"), r["events"])

    def test_non_event_record_is_not_an_event(self):
        v = L.check_event(self.W, self.good, self.docs)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "event-kind")

    def test_undated_event_refused(self):
        v = L.check_event(self.W, dict(self.event, date=""), self.docs)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "claim-dated")

    def test_event_with_no_participants_refused(self):
        v = L.check_event(self.W, dict(self.event, participants=[" "]), self.docs)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "event-participants")

    def test_event_without_declared_builders_refused(self):
        v = L.check_event(self.W, dict(self.event, builders=[]), self.docs)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "builders-declared")

    def test_event_attended_only_by_builders_refused(self):
        v = L.check_event(self.W, dict(self.event, participants=["Joe", "rob"], builders=["Joe", "Rob"]), self.docs)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "event-non-builder")

    def test_one_non_builder_among_builders_suffices(self):
        v = L.check_event(self.W, dict(self.event, participants=["Joe", "Rob"], builders=["Joe"]), self.docs)
        self.assertTrue(v[0], v[1]); self.assertEqual(v.details["non-builders"], ["Rob"])

    def test_event_whose_excerpt_does_not_name_the_gain_refused(self):
        v = L.check_event(self.W, dict(self.event, quote="Present: Joe, Rob, Murch.", names=["Rob"]), self.docs)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "names-in-card")

    def test_outside_receipt_licenses_realised(self):
        r = self.lic(card=self.R, recs=[self.orec])
        self.assertEqual((r["licensed"], r["verdict"]), ("REALISED", "verified"), r["outside-receipts"])

    def test_non_outside_receipt_record_refused(self):
        v = L.check_outside_receipt(self.R, self.event, self.docs)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "outside-receipt-kind")

    def test_outside_receipt_without_party_refused(self):
        v = L.check_outside_receipt(self.R, dict(self.orec, **{"outside-party": ""}), self.docs)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "outside-party-named")

    def test_outside_receipt_without_builders_refused(self):
        v = L.check_outside_receipt(self.R, dict(self.orec, builders=None), self.docs)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "builders-declared")

    def test_builder_is_not_an_outside_party(self):
        v = L.check_outside_receipt(self.R, dict(self.orec, **{"outside-party": "joe"}), self.docs)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "outside-party-not-builder")

    def test_public_artifact_not_naming_the_party_refused(self):
        """The planted bad case: a public artifact with no evidence that the party received it."""
        v = L.check_outside_receipt(self.R, dict(self.orec, **{"outside-party": "Mozilla"}), self.docs)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "outside-party-in-excerpt")

    def test_party_named_in_another_case_and_form_still_found(self):
        v = L.check_outside_receipt(self.R, dict(self.orec, **{"outside-party": "murch"}), self.docs)
        self.assertTrue(v[0], v[1])

    def test_realised_claim_with_only_an_event_is_witness_downgrade(self):
        r = self.lic(card=self.R, recs=[self.event])
        self.assertEqual((r["licensed"], r["verdict"]), ("WITNESS", "downgrade"))

    def test_witness_claim_with_outside_receipt_is_upgrade(self):
        r = self.lic(card=self.W, recs=[self.orec])
        self.assertEqual((r["licensed"], r["verdict"]), ("REALISED", "upgrade"))

    def test_reach_claim_with_nothing_is_unlicensed(self):
        r = self.lic(card=self.W, recs=[])
        self.assertEqual((r["licensed"], r["verdict"]), (None, "unlicensed"))


class Habit(Capability):
    """HABIT (use axis): requires CAPABILITY; bursts at two scales (Joe 2026-11-24)."""
    HC = dict(Capability.CARD, state="HABIT", habit={"n": 3, "w": 7, "m": 1, "M": 4})
    TODAY = __import__("datetime").date(2026, 11, 24)

    def setUp(self):
        super().setUp()
        self.ulog = os.path.join(self.d, "uses.log")
        open(self.ulog, "w").write("use log\n")
        self.docs["uses"] = {"path": self.ulog, "sha256": hashlib.sha256(b"use log\n").hexdigest(), "audience": "internal"}

    def uses(self, dates, user="Rob"):
        return [{"benefit": "B99", "kind": "use-report", "doc": "uses", "date": d, "reader": "t", "quote": "use log",
                 "user": user} for d in dates]

    def hab(self, dates, card=None, warrant=VALID, extra=()):
        return L.license_card(card or self.HC, [self.rcpt] + self.uses(dates) + list(extra), self.docs, {}, set(),
                              warrants=lambda e, r: warrant, today=self.TODAY)

    def test_one_burst_of_three_days_in_a_week_within_four_weeks_licenses_habit(self):
        """Joe's example: 3/7 days happening in only 1 of 4 weeks still counts (m=1, M=4)."""
        r = self.hab(["2026-11-03", "2026-11-04", "2026-11-06"])
        self.assertEqual((r["licensed"], r["verdict"], r["axes"]["use"]), ("HABIT", "verified", "HABIT"), r["habit"])

    def test_one_report_does_not_license_habit(self):
        r = self.hab(["2026-11-20"])
        self.assertEqual((r["licensed"], r["verdict"]), ("CAPABILITY", "downgrade"))
        self.assertEqual(r["evidence"][0]["failed-check"], "habit-bursts")

    def test_many_uses_on_one_day_are_one_day(self):
        r = self.hab(["2026-11-20"] * 5)
        self.assertEqual(r["licensed"], "CAPABILITY")

    def test_three_days_spread_across_windows_is_not_a_burst(self):
        r = self.hab(["2026-11-24", "2026-11-14", "2026-11-04"])
        self.assertEqual(r["licensed"], "CAPABILITY")

    def test_burst_older_than_the_m_windows_does_not_count(self):
        r = self.hab(["2026-10-01", "2026-10-02", "2026-10-03"])
        self.assertEqual(r["licensed"], "CAPABILITY")

    def test_uses_by_two_users_do_not_add_up(self):
        r = L.license_card(self.HC, [self.rcpt] + self.uses(["2026-11-20", "2026-11-21"], "Rob")
                           + self.uses(["2026-11-22"], "Murch"), self.docs, {}, set(), warrants=lambda e, r: VALID,
                           today=self.TODAY)
        self.assertEqual(r["licensed"], "CAPABILITY")

    def test_outer_scale_needs_m_bursts(self):
        card = dict(self.HC, habit={"n": 3, "w": 7, "m": 2, "M": 4})
        one = self.hab(["2026-11-03", "2026-11-04", "2026-11-06"], card=card)
        two = self.hab(["2026-11-03", "2026-11-04", "2026-11-06", "2026-11-18", "2026-11-19", "2026-11-20"], card=card)
        self.assertEqual((one["licensed"], two["licensed"]), ("CAPABILITY", "HABIT"))

    def test_habit_requires_capability(self):
        r = self.hab(["2026-11-03", "2026-11-04", "2026-11-06"], warrant=RED)
        self.assertNotEqual(r["licensed"], "HABIT")
        self.assertEqual(r["evidence"][0]["failed-check"], "habit-requires-capability")

    def test_card_without_habit_parameters_refused(self):
        for h in (None, {"n": 3, "w": 7}, {"n": 8, "w": 7, "m": 1, "M": 4}, {"n": 3, "w": 7, "m": 5, "M": 4}):
            r = self.hab(["2026-11-03", "2026-11-04", "2026-11-06"], card=dict(self.HC, habit=h))
            self.assertEqual(r["evidence"][0]["failed-check"], "habit-params", h)

    def test_parameters_as_strings_are_read(self):
        r = self.hab(["2026-11-03", "2026-11-04", "2026-11-06"], card=dict(self.HC, habit={"n": "3", "w": "7", "m": "1", "M": "4"}))
        self.assertEqual(r["licensed"], "HABIT")

    def test_use_report_without_user_does_not_count(self):
        v = L.check_use_report(self.HC, dict(self.uses(["2026-11-03"])[0], user=" "), self.docs)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "use-report-user")

    def test_use_report_kind_checked(self):
        v = L.check_use_report(self.HC, self.rcpt, self.docs)
        self.assertFalse(v[0]); self.assertEqual(v.details["failed-check"], "use-report-kind")

    def test_valid_use_report_passes(self):
        self.assertTrue(L.check_use_report(self.HC, self.uses(["2026-11-03"])[0], self.docs)[0])

    def test_days_eight_apart_are_not_in_one_window(self):
        """17, 20, 24 November: no 7-day window holds all three (17..23 and 20..26 hold two each)."""
        r = self.hab(["2026-11-17", "2026-11-20", "2026-11-24"])
        self.assertEqual(r["licensed"], "CAPABILITY")

    def test_burst_boundary_is_inclusive(self):
        """Window ends today and starts w-1 days before: days 18..24 are one window."""
        r = self.hab(["2026-11-18", "2026-11-21", "2026-11-24"])
        self.assertEqual(r["licensed"], "HABIT")


# Each named check, with its false-pass (must not license) and false-fail (must license) cases.
class Grading(Base):
    """Four-level grading (strength model + answers 1-6). Details are those the checks return."""
    OTHERS = ["run the software across their teams", "shared models"]

    def claim(self, **kw):
        return dict({"kind": "claim", "ok": True, "doc": "app", "audience": "external",
                     "quote": "q", "gain-words": ["retain", "reusable strategies"]}, **kw)

    def g(self, d, contests=(), others=None):
        return L.grade_detail(d, CARD, self.OTHERS if others is None else others, contests)

    def contest(self, against, outcome, **target):
        return {"id": "C1", "card": "B99", "target": dict({"kind": "claim", "doc": "app"}, **target),
                "against": against, "contested-by": "x", "date": "2026-11-24", "argument": "a",
                "settlement": {"by": "y", "modality": "document-check", "method": "m",
                               "outcome": outcome, "reason": "r", "date": "2026-11-24"}}

    # promised-external
    def test_external_specific_two_words_is_strong(self):
        self.assertEqual(self.g(self.claim())[0], "strong")

    def test_internal_document_is_weak(self):
        self.assertEqual(self.g(self.claim(audience="internal"))[:2], ("weak", "promised-external"))

    # promised-specific (stems: B02 "share" vs B13 "shared")
    def test_gain_word_shared_with_another_card_by_stem_is_weak(self):
        d = self.claim(**{"gain-words": ["share", "model"]})
        self.assertEqual(self.g(d)[:2], ("weak", "promised-specific"))

    def test_one_specific_word_among_shared_suffices(self):
        d = self.claim(**{"gain-words": ["share", "retain"]})
        self.assertEqual(self.g(d)[0], "strong")

    # naming-cap
    def test_single_gain_word_caps_at_weak(self):
        self.assertEqual(self.g(self.claim(**{"gain-words": ["retain"]}))[:2], ("weak", "naming-cap"))

    # naming-verified-by-contest
    def test_upheld_contest_on_the_pass_lifts_the_cap(self):
        d = self.claim(**{"gain-words": ["retain"]})
        self.assertEqual(self.g(d, [self.contest("pass", "upheld")])[0], "strong")

    def test_contest_on_another_document_does_not_lift_the_cap(self):
        d = self.claim(**{"gain-words": ["retain"]})
        self.assertEqual(self.g(d, [self.contest("pass", "upheld", doc="other")])[0], "weak")

    def test_upheld_contest_on_a_fail_does_not_lift_the_cap(self):
        d = self.claim(**{"gain-words": ["retain"]})
        self.assertEqual(self.g(d, [self.contest("fail", "upheld")])[0], "weak")

    def test_unsettled_contest_does_not_lift_the_cap(self):
        c = self.contest("pass", "upheld"); c["settlement"] = None
        self.assertEqual(self.g(self.claim(**{"gain-words": ["retain"]}), [c])[0], "weak")

    # contest-overturned-against
    def test_overturned_contest_on_a_pass_is_against(self):
        self.assertEqual(self.g(self.claim(), [self.contest("pass", "overturned")])[:2],
                         ("against", "contest-overturned-against"))

    def test_upheld_contest_on_a_fail_does_not_make_a_pass_against(self):
        self.assertEqual(self.g(self.claim(), [self.contest("fail", "upheld")])[0], "strong")

    # pending-accepted-started
    def test_accepted_started_link_is_strong(self):
        d = {"kind": "open-work", "ok": True, "link": "accepted", "state": "started", "item": "M-x"}
        self.assertEqual(self.g(d)[0], "strong")

    def test_argued_link_or_unstarted_item_is_weak(self):
        for link, state in (("argued", "started"), ("accepted", "unstarted")):
            d = {"kind": "open-work", "ok": True, "link": link, "state": state, "item": "M-x"}
            self.assertEqual(self.g(d)[0], "weak")

    # pending-completed-reread / pending-cancelled-against (claude-14 2026-11-24)
    def closed(self, st, item="M-x"):
        return {"kind": "open-work", "ok": False, "failed-check": "item-open", "state": st, "item": item}

    def test_completed_item_is_none_and_flags_a_reread(self):
        self.assertEqual(self.g(self.closed("completed"))[:2], ("none", "pending-completed-reread"))
        st = self.card([self.closed("completed"),
                        {"kind": "open-work", "ok": True, "link": "argued", "state": "started", "item": "a"}])
        self.assertEqual((st["grade"], st["against"], st["re-read"]), ("weak", [], ["M-x"]))

    def test_open_item_flags_no_reread(self):
        st = self.card([{"kind": "open-work", "ok": True, "link": "argued", "state": "started", "item": "a"}])
        self.assertEqual(st["re-read"], [])

    def test_cancelled_item_with_no_other_open_link_is_against(self):
        st = self.card([self.closed("cancelled")], lic=None)
        self.assertEqual((st["grade"], len(st["against"])), ("against", 1))

    def test_cancelled_item_beside_an_open_linked_item_is_none(self):
        st = self.card([self.closed("cancelled"),
                        {"kind": "open-work", "ok": True, "link": "argued", "state": "started", "item": "a"}])
        self.assertEqual((st["grade"], st["against"]), ("weak", []))

    def test_item_missing_from_giraffe_is_none_not_against(self):
        d = {"kind": "open-work", "ok": False, "failed-check": "item-in-giraffe", "item": "M-x"}
        self.assertEqual(self.g(d)[0], "none")

    # capability-warrant-against
    def test_stale_warrant_is_against(self):
        d = {"kind": "receipt", "ok": False, "failed-check": "warrant-valid-now", "warrant-reason": "stale-sha"}
        self.assertEqual(self.g(d)[:2], ("against", "capability-warrant-against"))

    def test_unreachable_registry_or_missing_entry_is_none(self):
        for why in ("registry-unreachable", "missing-entry"):
            d = {"kind": "receipt", "ok": False, "failed-check": "warrant-valid-now", "warrant-reason": why}
            self.assertEqual(self.g(d)[0], "none")

    # reach-graded
    def test_event_with_two_gain_words_is_strong_with_one_is_weak(self):
        ev = {"kind": "event", "ok": True, "doc": "app", "gain-words": ["retain", "strategies"]}
        self.assertEqual(self.g(ev)[:2], ("strong", "reach-graded"))
        self.assertEqual(self.g(dict(ev, **{"gain-words": ["retain"]}))[0], "weak")

    # habit-holds
    def test_holding_habit_is_strong_failing_is_none(self):
        self.assertEqual(self.g({"kind": "habit", "ok": True, "reason": "r"})[0], "strong")
        self.assertEqual(self.g({"kind": "habit", "ok": False, "failed-check": "habit-bursts"})[0], "none")

    # card-net
    def card(self, evidence, lic="PENDING"):
        r = {"id": "B99", "licensed": lic, "evidence": evidence}
        return L.grade_card(r, [CARD, {"id": "B01", "gain": "shared models"}])["strength"]

    def test_card_grade_is_best_supporting_result(self):
        ev = [{"kind": "open-work", "ok": True, "link": "argued", "state": "started", "item": "a"},
              {"kind": "open-work", "ok": True, "link": "accepted", "state": "started", "item": "b"}]
        self.assertEqual(self.card(ev)["grade"], "strong")

    def test_against_moves_the_card_down_one_level(self):
        ev = [{"kind": "open-work", "ok": True, "link": "accepted", "state": "started", "item": "a"},
              {"kind": "receipt", "ok": False, "failed-check": "warrant-valid-now", "warrant-reason": "stale-sha"}]
        st = self.card(ev)
        self.assertEqual((st["best"], st["grade"], len(st["against"])), ("strong", "weak", 1))

    def test_unlicensed_card_with_against_is_against_without_is_none(self):
        bad = [{"kind": "open-work", "ok": False, "failed-check": "item-open", "state": "cancelled", "item": "b"}]
        self.assertEqual(self.card(bad, lic=None)["grade"], "against")
        self.assertEqual(self.card([], lic=None)["grade"], "none")

    def test_other_kinds_do_not_support_the_licensed_state(self):
        ev = [self.claim(), {"kind": "open-work", "ok": True, "link": "argued", "state": "started", "item": "a"}]
        self.assertEqual(self.card(ev)["best"], "weak")

    def test_real_claim_details_carry_what_grading_needs(self):
        r = self.lic()
        L.grade_card(r, [CARD, {"id": "B01", "gain": "shared models"}])
        d = r["evidence"][0]
        self.assertEqual((d["audience"], d["gain-words"]), ("external", ["retain"]))
        self.assertEqual((d["grade"], d["grade-rule"], r["strength"]["grade"]), ("weak", "naming-cap", "weak"))


GRADE_CASES = {
    "promised-external": ("test_internal_document_is_weak", "test_external_specific_two_words_is_strong"),
    "promised-specific": ("test_gain_word_shared_with_another_card_by_stem_is_weak", "test_one_specific_word_among_shared_suffices"),
    "naming-cap": ("test_single_gain_word_caps_at_weak", "test_external_specific_two_words_is_strong"),
    "naming-verified-by-contest": ("test_upheld_contest_on_a_fail_does_not_lift_the_cap", "test_upheld_contest_on_the_pass_lifts_the_cap"),
    "pending-accepted-started": ("test_argued_link_or_unstarted_item_is_weak", "test_accepted_started_link_is_strong"),
    "pending-completed-reread": ("test_open_item_flags_no_reread", "test_completed_item_is_none_and_flags_a_reread"),
    "pending-cancelled-against": ("test_cancelled_item_beside_an_open_linked_item_is_none", "test_cancelled_item_with_no_other_open_link_is_against"),
    "capability-warrant-against": ("test_unreachable_registry_or_missing_entry_is_none", "test_stale_warrant_is_against"),
    "contest-overturned-against": ("test_upheld_contest_on_a_fail_does_not_make_a_pass_against", "test_overturned_contest_on_a_pass_is_against"),
    "reach-graded": ("test_event_with_two_gain_words_is_strong_with_one_is_weak", "test_event_with_two_gain_words_is_strong_with_one_is_weak"),
    "habit-holds": ("test_holding_habit_is_strong_failing_is_none", "test_holding_habit_is_strong_failing_is_none"),
    "card-net": ("test_unlicensed_card_with_against_is_against_without_is_none", "test_against_moves_the_card_down_one_level"),
}


class GradeTwoSided(unittest.TestCase):
    """Each grading rule has a case where it does not raise (or lower) and one where it does."""
    def test_every_grade_rule_has_both_sides(self):
        self.assertEqual(set(GRADE_CASES), set(L.GRADE_RULES))
        for rule, (no, yes) in GRADE_CASES.items():
            self.assertTrue(hasattr(Grading, no) and hasattr(Grading, yes), rule)


CASES = {
    "claim-kind": (["FalsePassExtra.test_non_claim_record_refused"], ["Promised.test_good_claim_licenses_promised"]),
    "claim-dated": (["Promised.test_undated_claim_refused"], ["FalseFail.test_dated_claim_in_any_date_form_licenses"]),
    "event-kind": (["Reach.test_non_event_record_is_not_an_event"], ["Reach.test_event_with_a_non_builder_present_licenses_witness"]),
    "event-participants": (["Reach.test_event_with_no_participants_refused"], ["Reach.test_one_non_builder_among_builders_suffices"]),
    "builders-declared": (["Reach.test_event_without_declared_builders_refused", "Reach.test_outside_receipt_without_builders_refused"], ["Reach.test_event_with_a_non_builder_present_licenses_witness", "Reach.test_outside_receipt_licenses_realised"]),
    "event-non-builder": (["Reach.test_event_attended_only_by_builders_refused"], ["Reach.test_one_non_builder_among_builders_suffices"]),
    "outside-receipt-kind": (["Reach.test_non_outside_receipt_record_refused"], ["Reach.test_outside_receipt_licenses_realised"]),
    "outside-party-named": (["Reach.test_outside_receipt_without_party_refused"], ["Reach.test_outside_receipt_licenses_realised"]),
    "outside-party-not-builder": (["Reach.test_builder_is_not_an_outside_party"], ["Reach.test_outside_receipt_licenses_realised"]),
    "outside-party-in-excerpt": (["Reach.test_public_artifact_not_naming_the_party_refused"], ["Reach.test_party_named_in_another_case_and_form_still_found"]),
    "reach-axis-verdict": (["Reach.test_realised_claim_with_only_an_event_is_witness_downgrade", "Reach.test_reach_claim_with_nothing_is_unlicensed", "Pending.test_witness_claim_without_event_is_held_at_availability"], ["Reach.test_witness_claim_with_outside_receipt_is_upgrade", "Reach.test_event_with_a_non_builder_present_licenses_witness"]),
    "use-report-kind": (["Habit.test_use_report_kind_checked"], ["Habit.test_valid_use_report_passes"]),
    "use-report-user": (["Habit.test_use_report_without_user_does_not_count"], ["Habit.test_valid_use_report_passes"]),
    "habit-requires-capability": (["Habit.test_habit_requires_capability"], ["Habit.test_one_burst_of_three_days_in_a_week_within_four_weeks_licenses_habit"]),
    "habit-params": (["Habit.test_card_without_habit_parameters_refused"], ["Habit.test_parameters_as_strings_are_read"]),
    "habit-bursts": (["Habit.test_one_report_does_not_license_habit", "Habit.test_many_uses_on_one_day_are_one_day", "Habit.test_three_days_spread_across_windows_is_not_a_burst", "Habit.test_burst_older_than_the_m_windows_does_not_count", "Habit.test_uses_by_two_users_do_not_add_up", "Habit.test_days_eight_apart_are_not_in_one_window"], ["Habit.test_one_burst_of_three_days_in_a_week_within_four_weeks_licenses_habit", "Habit.test_outer_scale_needs_m_bursts", "Habit.test_burst_boundary_is_inclusive"]),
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
    "names-gain": (["Reach.test_event_whose_excerpt_does_not_name_the_gain_refused", "Promised.test_names_only_beneficiary_or_setting_refused", "Promised.test_setting_word_in_statement_but_not_beneficiary_refused"], ["Promised.test_one_gain_word_beside_beneficiary_words_passes", "FalseFail.test_b06_rolling_out_software_licenses"]),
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
