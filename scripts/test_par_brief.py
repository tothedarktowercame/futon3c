import datetime as dt
import json
import os
import tempfile
import unittest

import par_brief


NOW = dt.datetime(2026, 12, 2, tzinfo=dt.timezone.utc)


def frame(name, verdict=None, ports=None, ma=None, reply=None):
    want = "Please %s." % name
    value = {
        "turn": {"evidence_id": "turn-" + name, "at": "2026-12-01T12:00:00Z"},
        "record": {"session_id": "session-" + name, "agent_id": "agent-" + name},
        "parse": {"fragments": [{"sentence": "s1", "text": want,
                                    "combined": "ask-action",
                                    "labels": [{"intent": "ask-action"}]}]},
    }
    if verdict:
        value["alignment"] = {"acts": [{"act": "act-" + name,
                                           "kind": "ask-action", "text": want,
                                           "verdict": verdict}]}
    if ports:
        value["ports"] = ports
    if ma:
        value["observed"] = {"evidence_id": "ma-" + name,
                              "observations": ma}
    if reply is not None:
        value["reply"] = {"evidence_id": "reply-" + name, **reply}
    return value


class ParBriefTest(unittest.TestCase):
    def test_classifies_kept_dropped_open_and_unknown_with_sources(self):
        kept = frame("kept", verdict="answered")
        red = frame("red", ma="* 🔴 this was dropped")
        open_ = frame("open", ports={"still_open": [{"act": "act-open",
                                                       "kind": "ask-action",
                                                       "text": "Please open."}],
                                           "closed_this_turn": []})
        unknown = frame("unknown", reply={"unanswered": []})
        brief = par_brief.build_brief([kept, red, open_, unknown],
                                      NOW - dt.timedelta(days=1), NOW)
        by_text = {item["text"]: item for item in brief["intentions"]}
        self.assertEqual(by_text["Please kept."]["state"], "kept")
        self.assertEqual(by_text["Please kept."]["evidence"][0]["source"], "turn-kept")
        self.assertEqual(by_text["Please red."]["state"], "dropped")
        self.assertEqual(by_text["Please red."]["evidence"][0]["source"], "ma-red")
        self.assertEqual(by_text["Please open."]["state"], "dropped")
        self.assertEqual(by_text["Please open."]["evidence"][0]["source"], "turn-open")
        self.assertEqual(by_text["Please unknown."]["state"], "unknown")
        self.assertEqual(by_text["Please unknown."]["evidence"][0]["source"], "turn-unknown")
        self.assertEqual([item["state"] for item in brief["intentions"]][:3],
                         ["dropped", "dropped", "unknown"])

    def test_reply_does_not_override_negative_alignment(self):
        negative = frame("negative", verdict="not-answered",
                         reply={"unanswered": [], "paragraphs": [{"body": "looks complete"}]})
        brief = par_brief.build_brief([negative], NOW - dt.timedelta(days=1), NOW)
        self.assertEqual(brief["intentions"][0]["state"], "dropped")

    def test_unanswered_want_is_dropped_and_markdown_has_empty_facilitator_sections(self):
        unanswered = frame("unanswered", reply={"unanswered": ["s1"]})
        brief = par_brief.build_brief([unanswered], NOW - dt.timedelta(days=1), NOW)
        text = par_brief.render_markdown(brief)
        self.assertEqual(brief["intentions"][0]["state"], "dropped")
        self.assertIn("reply-unanswered", str(brief["intentions"][0]["evidence"]))
        self.assertIn("## 4. Takeaways\n\n\n## 5. Next steps", text)

    def test_perspective_is_verbatim_and_carries_both_ids(self):
        observed = frame("view", ma="Date: Dec 1\n* 🟡 exact observation words")
        brief = par_brief.build_brief([observed], NOW - dt.timedelta(days=1), NOW)
        item = brief["perspectives"][0]
        self.assertEqual(item["line"], "* 🟡 exact observation words")
        self.assertEqual(item["source"], "ma-view")
        self.assertEqual(item["turn_source"], "turn-view")

    def test_previous_next_step_gets_previous_brief_as_source(self):
        with tempfile.TemporaryDirectory() as directory:
            path = os.path.join(directory, "par-brief-2026-12-01.json")
            with open(path, "w", encoding="utf-8") as handle:
                json.dump({"next_steps": ["Facilitate this"]}, handle)
            self.assertEqual(par_brief.carried_steps(path),
                             [{"text": "Facilitate this", "source": path}])


if __name__ == "__main__":
    unittest.main()
