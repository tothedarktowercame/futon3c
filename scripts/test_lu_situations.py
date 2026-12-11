import unittest
from unittest.mock import patch
from urllib.parse import parse_qs, urlsplit

import lu_situations as lu


class HyperedgePagingTest(unittest.TestCase):
    def test_follows_opaque_after_cursor_to_the_second_page(self):
        cursor = "hx:lu.occurrence.a"
        first, second = {"hx/id": cursor}, {"hx/id": "hx:lu.occurrence.b"}
        with patch.object(lu, "_get_json", side_effect=[
                {"hyperedges": [first], "next-cursor": cursor},
                {"hyperedges": [second]}]) as get:
            self.assertEqual([first, second], lu.fetch_edges())
            params = [parse_qs(urlsplit(call.args[0]).query) for call in get.call_args_list]
            self.assertNotIn("after", params[0])
            self.assertEqual([cursor], params[1]["after"])
            self.assertNotIn("cursor-at", params[1])

    def test_repeated_cursor_is_not_a_successful_partial_rebuild(self):
        with patch.object(lu, "_get_json", return_value={"hyperedges": [], "next-cursor": "stuck"}):
            with self.assertRaisesRegex(ValueError, "repeated hyperedge cursor"):
                lu.fetch_edges()


class RebuildIdentityTest(unittest.TestCase):
    # These two actual archive file IDs share the same session and agent turn.
    SID = "e-lu-413aa480684b17dba647"
    PATTERN = "ukrns/computation-as-exploration"
    SESSION = "db7c847a-0d68-4f14-bb4d-c8a4e254b3ec"
    TURN = "lon-claude-4-turn-51"

    def test_explicit_record_id_is_distinct_from_agent_turn(self):
        body = {"record": self.TURN, "record-id": "turn-qIP3lo"}
        self.assertEqual("turn-qIP3lo", lu.resolve_record_id(body, self.SID, self.PATTERN, None))
        with self.assertRaisesRegex(ValueError, "invalid explicit"):
            lu.resolve_record_id({**body, "record-id": self.TURN}, self.SID, self.PATTERN, None)

    def test_legacy_hash_disambiguates_same_session_and_same_agent_turn(self):
        body = {"record": self.TURN, "session": self.SESSION}
        index = {(self.SESSION, self.TURN): [("turn-c80NsV", "2026-11-14T18:37:30Z"),
                                             ("turn-qIP3lo", "2026-11-16T07:47:06Z")]}
        self.assertEqual("turn-qIP3lo", lu.resolve_record_id(body, self.SID, self.PATTERN, index))
        index[(self.SESSION, self.TURN)].pop()
        with self.assertRaisesRegex(ValueError, "cannot prove exact legacy"):
            lu.resolve_record_id(body, self.SID, self.PATTERN, index)

    def test_unproven_legacy_row_cannot_publish_a_sidecar(self):
        entry = {"evidence/body": {"session": self.SESSION, "record": self.TURN}}
        edge = {"hx/props": {"roles": {"situation": self.SID, "pattern": self.PATTERN}}}
        with patch.object(lu, "fetch_edges", return_value=[edge]), \
                patch.object(lu, "fetch_evidence", return_value={self.SID: entry}), \
                patch.object(lu, "legacy_record_index", return_value={}), \
                patch.object(lu, "_atomic_write") as publish:
            with self.assertRaisesRegex(ValueError, "cannot prove exact legacy"):
                lu.build(lu.DEFAULT_MODEL, "unused", "unused")
            publish.assert_not_called()


if __name__ == "__main__":
    unittest.main()
