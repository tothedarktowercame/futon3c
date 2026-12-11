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


if __name__ == "__main__":
    unittest.main()
