"""Two-sided planted cases for R1 per-entity change events (contract row 6; claude-5 2026-11-24)."""
import json, os, sys, tempfile, unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import r1_entity_events as E

B01 = ('benefit:B01  availability:PENDING  verified:row7/PENDING (item open; warrant test-registry-aaaa) '
       '· link argued  "M-turns-first open (started); link argued"  org@602ba33b  claude-5  2026-11-23')
B02 = ('benefit:B02  availability:PROMISED  verified:row7/PROMISED (claim pinned; warrant test-registry-aaaa)  '
       '"claim in demo-reel@37a559a2"  org@602ba33b  claude-5  2026-11-23')
WAY = ('way:selection-gives-a-reason  holding  verified:probe selection-reason  rule  sanction:exists  '
       '"therefore D"  probe:selection-reason@a16076d2  probe selection-reason  2026-11-24T17:42')
LINK = ('link  item:M-webarxana  would-close  gap:G4  argued  (item started)  '
        'survey:gaps/open-items.tsv  claude-5  2026-11-23  model')
HEAD = "# R1 draft\n## benefits\n"
SRC = {"seed.edn": "abc"}


def r1(*lines):
    return E.parse_r1(HEAD + "\n".join(lines) + "\n")


def diff(old, new):
    return E.diff_entities(r1(*old), r1(*new), SRC, "T")


class Parse(unittest.TestCase):
    def test_kinds_parsed(self):
        p = r1(B01, WAY, LINK)
        self.assertEqual(p["benefit:B01"]["state"], "availability:PENDING")
        self.assertEqual(p["benefit:B01"]["pin"], "org@602ba33b")
        self.assertEqual(p["way:selection-gives-a-reason"]["evidence"], "therefore D")
        self.assertEqual(p["way:selection-gives-a-reason"]["pin"], "probe:selection-reason@a16076d2")
        self.assertEqual(p["link:item:M-webarxana would-close gap:G4"]["modality"], "argued")

    def test_comments_and_blanks_are_not_entities(self):
        self.assertEqual(set(r1(B01, "", "# x  y  z  w")), {"benefit:B01"})


class Events(unittest.TestCase):
    def test_one_card_state_change_is_exactly_one_event(self):
        moved = B02.replace("availability:PROMISED", "availability:PENDING")
        ev = diff([B01, B02, WAY], [B01, moved, WAY])
        self.assertEqual([e["entity"] for e in ev], ["benefit:B02"])
        self.assertEqual(ev[0]["from"]["state"], "availability:PROMISED")
        self.assertEqual(ev[0]["to"]["state"], "availability:PENDING")
        self.assertEqual((ev[0]["evidence"], ev[0]["pin"]), ("claim in demo-reel@37a559a2", "org@602ba33b"))
        self.assertEqual(ev[0]["sources"], SRC)

    def test_date_and_reader_only_change_is_no_event(self):
        later = [B01.replace("claude-5  2026-11-23", "claude-14  2026-11-25"),
                 WAY.replace("2026-11-24T17:42", "2026-11-24T18:00")]
        self.assertEqual(diff([B01, WAY], later), [])

    def test_evidence_or_pin_text_only_is_one_evidence_event_and_no_state_event(self):
        new = B02.replace("demo-reel@37a559a2", "demo-reel@deadbeef").replace("org@602ba33b", "org@11111111")
        ev = diff([B01, B02], [B01, new])
        self.assertEqual([(e["kind"], e["entity"]) for e in ev], [("evidence", "benefit:B02")])
        self.assertEqual(ev[0]["from"], {"evidence": "claim in demo-reel@37a559a2", "pin": "org@602ba33b"})
        self.assertEqual(ev[0]["to"], {"evidence": "claim in demo-reel@deadbeef", "pin": "org@11111111"})
        self.assertEqual(ev[0]["belief"]["state"], "availability:PROMISED")

    def test_pin_only_change_is_an_evidence_event(self):
        ev = diff([B02], [B02.replace("org@602ba33b", "org@11111111")])
        self.assertEqual([e["kind"] for e in ev], ["evidence"])

    def test_state_move_with_new_evidence_is_one_state_event_only(self):
        moved = B02.replace("PROMISED", "PENDING").replace("demo-reel@37a559a2", "demo-reel@deadbeef")
        self.assertEqual([e["kind"] for e in diff([B02], [moved])], ["state"])

    def test_state_key_unchanged_by_kind_field(self):
        moved = B02.replace("PROMISED", "PENDING")
        ev = diff([B02], [moved])[0]
        self.assertEqual(ev["key"], E.event_key("benefit:B02", ev["from"], ev["to"], SRC))

    def test_warrant_in_modality_parenthetical_is_no_event(self):
        self.assertEqual(diff([B01], [B01.replace("test-registry-aaaa", "test-registry-bbbb")]), [])

    def test_modality_argued_to_verified_same_state_is_one_event(self):
        argued = B02.replace("verified:row7/PROMISED (claim pinned; warrant test-registry-aaaa)", "argued")
        ev = diff([argued], [B02])
        self.assertEqual(len(ev), 1)
        self.assertEqual((ev[0]["from"]["modality"], ev[0]["to"]["modality"]), ("argued", "verified:row7/PROMISED"))

    def test_link_modality_change_is_one_event(self):
        self.assertEqual(len(diff([LINK], [LINK.replace("  argued  ", "  verified:x  ")])), 1)

    def test_disappears_and_appears(self):
        gone = diff([B01, B02], [B01])
        self.assertEqual((len(gone), gone[0]["to"], gone[0]["pin"]), (1, None, "org@602ba33b"))
        came = diff([B01], [B01, B02])
        self.assertEqual((len(came), came[0]["from"]), (1, None))

    def test_key_depends_on_change_and_sources(self):
        moved = B02.replace("PROMISED", "PENDING")
        k1 = E.diff_entities(r1(B02), r1(moved), SRC, "T1")[0]["key"]
        k2 = E.diff_entities(r1(B02), r1(moved), SRC, "T2")[0]["key"]
        k3 = E.diff_entities(r1(B02), r1(moved), {"seed.edn": "other"}, "T1")[0]["key"]
        self.assertEqual(k1, k2)
        self.assertNotEqual(k1, k3)


class Main(unittest.TestCase):
    def setUp(self):
        d = tempfile.mkdtemp()
        self.r1, self.snap, self.log = (os.path.join(d, n) for n in ("R1.md", "snap.json", "ev.jsonl"))
        self.src = os.path.join(d, "seed.edn")
        with open(self.src, "w") as f:
            f.write("seed")

    def run_with(self, *lines):
        with open(self.r1, "w") as f:
            f.write(HEAD + "\n".join(lines) + "\n")
        E.main(self.r1, self.snap, self.log, [self.src, self.src + ".missing"], at="T")
        return [json.loads(l) for l in open(self.log)] if os.path.exists(self.log) else []

    def test_first_run_writes_snapshot_and_emits_nothing(self):
        self.assertEqual(self.run_with(B01, B02), [])
        self.assertEqual(set(json.load(open(self.snap))), {"benefit:B01", "benefit:B02"})

    def test_rerun_with_nothing_changed_appends_nothing(self):
        self.run_with(B01, B02)
        self.assertEqual(self.run_with(B01, B02), [])

    def test_change_logged_once_and_rerun_dedupes(self):
        self.run_with(B01, B02)
        moved = B02.replace("PROMISED", "PENDING")
        self.assertEqual(len(self.run_with(B01, moved)), 1)
        # Re-present the old snapshot (as after a restore): the same change, same sources, is not logged twice.
        json.dump(E.parse_r1(HEAD + B01 + "\n" + B02 + "\n"), open(self.snap, "w"))
        self.assertEqual(len(self.run_with(B01, moved)), 1)

    def test_planted_evidence_only_change_logs_one_evidence_event_zero_state(self):
        self.run_with(B01, B02)
        log = self.run_with(B01, B02.replace("demo-reel@37a559a2", "demo-reel@deadbeef"))
        self.assertEqual([(e["kind"], e["entity"]) for e in log], [("evidence", "benefit:B02")])
        self.assertEqual(len(self.run_with(B01, B02.replace("demo-reel@37a559a2", "demo-reel@deadbeef"))), 1)

    def test_missing_source_is_none_not_an_error(self):
        self.run_with(B02)
        ev = self.run_with()
        self.assertEqual(len(ev), 1)
        self.assertIsNone(ev[0]["sources"][self.src + ".missing"])
        self.assertIsNotNone(ev[0]["sources"][self.src])


if __name__ == "__main__":
    unittest.main()
