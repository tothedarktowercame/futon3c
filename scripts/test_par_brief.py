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
        red = frame("red", verdict="declined", ma="* ✅ unrelated work finished")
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
        self.assertEqual(by_text["Please red."]["state"], "open")
        self.assertEqual(by_text["Please red."]["evidence"][0]["kind"], "alignment")
        # opened in its own turn and no later turn in the session: unknown
        self.assertEqual(by_text["Please open."]["state"], "unknown")
        self.assertEqual(by_text["Please unknown."]["state"], "unknown")
        self.assertEqual(by_text["Please unknown."]["evidence"][0]["source"], "turn-unknown")
        self.assertEqual([item["state"] for item in brief["intentions"]][:1],
                         ["open"])

    def test_reply_does_not_override_negative_alignment(self):
        negative = frame("negative", verdict="not-answered",
                         reply={"unanswered": [], "paragraphs": [{"body": "looks complete"}]})
        brief = par_brief.build_brief([negative], NOW - dt.timedelta(days=1), NOW)
        self.assertEqual(brief["intentions"][0]["state"], "open")

    def test_unanswered_want_is_unacknowledged_and_markdown_has_empty_facilitator_sections(self):
        unanswered = frame("unanswered", reply={"unanswered": ["s1"]})
        brief = par_brief.build_brief([unanswered], NOW - dt.timedelta(days=1), NOW)
        text = par_brief.render_markdown(brief)
        self.assertEqual(brief["intentions"][0]["state"], "unacknowledged")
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


def opened(name, at, act="act-x"):
    f = frame(name, ports={"still_open": [{"act": act, "kind": "ask-action",
                                          "text": "Please %s." % name}],
                           "closed_this_turn": []})
    f["turn"]["at"] = at
    f["record"]["session_id"] = "s"
    return f


def later(name, at, still=(), closed=()):
    f = {"turn": {"evidence_id": "turn-" + name, "at": at},
         "record": {"session_id": "s", "agent_id": "a"},
         "parse": {"fragments": []},
         "ports": {"still_open": [{"act": a} for a in still],
                   "closed_this_turn": [{"act": a} for a in closed]}}
    return f


class OpenPortTest(unittest.TestCase):
    def test_closed_in_a_later_turn_is_kept(self):
        b = par_brief.build_brief([opened("w", "2026-12-01T10:00:00Z"),
                                   later("l", "2026-12-01T11:00:00Z", closed=["act-x"])],
                                  NOW - dt.timedelta(days=1), NOW)
        self.assertEqual(b["intentions"][0]["state"], "kept")
        self.assertEqual(b["intentions"][0]["evidence"][0]["source"], "turn-l")

    def test_still_open_at_the_last_turn_is_dropped(self):
        b = par_brief.build_brief([opened("w", "2026-12-01T10:00:00Z"),
                                   later("l1", "2026-12-01T11:00:00Z", still=["act-x"]),
                                   later("l2", "2026-12-01T12:00:00Z", still=["act-x"])],
                                  NOW - dt.timedelta(days=1), NOW)
        self.assertEqual(b["intentions"][0]["state"], "open")
        self.assertEqual(b["intentions"][0]["evidence"][0]["source"], "turn-l2")


class ReviewFixTest(unittest.TestCase):
    """claude-30's review of 3294bf4ed: the first live run called 1,239 of
    1,773 wants dropped, mostly from a missing bracket quote and from 馬's 🔴,
    which marks importance, not an outcome."""

    def test_ma_red_is_a_priority_not_an_outcome(self):
        important = frame("important", ma="* 🔴 (12:00) User asked for X")
        brief = par_brief.build_brief([important], NOW - dt.timedelta(days=1), NOW)
        self.assertEqual(brief["intentions"][0]["state"], "unknown")
        self.assertEqual(brief["perspectives"][0]["mark"], "🔴")

    def test_ma_tick_does_not_keep_every_want_in_the_turn(self):
        ticked = frame("ticked", ma="* ✅ some other job done")
        brief = par_brief.build_brief([ticked], NOW - dt.timedelta(days=1), NOW)
        self.assertEqual(brief["intentions"][0]["state"], "unknown")

    def test_repeated_prompt_is_one_want_with_its_count(self):
        first = frame("loop", verdict="declined")
        second = frame("loop", verdict="answered")
        second["turn"] = {"evidence_id": "turn-loop-2", "at": "2026-12-01T13:00:00Z"}
        brief = par_brief.build_brief([first, second], NOW - dt.timedelta(days=1), NOW)
        self.assertEqual(len(brief["intentions"]), 1)
        item = brief["intentions"][0]
        self.assertEqual((item["repeats"], item["state"], item["source"]),
                         (2, "kept", "turn-loop-2"))
        self.assertIn("(sent 2 times)", par_brief.render_markdown(brief))

    def test_list_marker_fragment_is_not_a_want(self):
        marker = frame("marker")
        marker["parse"]["fragments"][0]["text"] = "1."
        brief = par_brief.build_brief([marker], NOW - dt.timedelta(days=1), NOW)
        self.assertEqual(brief["intentions"], [])


if __name__ == "__main__":
    unittest.main()
