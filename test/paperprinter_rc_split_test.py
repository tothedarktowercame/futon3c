import importlib.util
import json
from pathlib import Path
import unittest

ROOT = Path(__file__).parents[1]
SPEC = importlib.util.spec_from_file_location("splitter", ROOT / "scripts/paperprinter_rc_split.py")
splitter = importlib.util.module_from_spec(SPEC); SPEC.loader.exec_module(splitter)


def rows(modules):
    return [json.dumps({"module": module, "declaration": str(index)}) + "\n"
            for index, module in enumerate(modules)]


class SplitterTest(unittest.TestCase):
    def test_single_module_is_split_contiguously_across_workers(self):
        source = rows(["one"] * 5)
        shards = splitter.split_lines(source, 2)
        self.assertEqual([3, 2], list(map(len, shards)))
        self.assertEqual(source, [line for shard in shards for line in shard])

    def test_multiple_modules_are_not_split(self):
        source = rows(["a", "a", "b", "b", "b"])
        shards = splitter.split_lines(source, 2)
        for module in ("a", "b"):
            self.assertEqual(1, sum(any(json.loads(line)["module"] == module for line in shard)
                                    for shard in shards))

    def test_more_workers_than_records_does_not_make_empty_shards(self):
        self.assertEqual([1, 1], list(map(len, splitter.split_lines(rows(["a", "a"]), 8))))


if __name__ == "__main__":
    unittest.main()
