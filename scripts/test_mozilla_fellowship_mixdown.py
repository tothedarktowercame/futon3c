#!/usr/bin/env python3
import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

from mozilla_fellowship_mixdown import annotate_source, mixdown, section_counts


class MixdownTest(unittest.TestCase):
    def test_strips_prompts_comments_and_empty_sections(self):
        source = """# Application

## Kept section
### Kept answer
#### What did Joe say?
<!-- turn-1 -->
Joe's words survive.

### Empty answer
#### What remains to write?

## Entirely empty section
### Empty child
#### Missing evidence
"""
        result = mixdown(source)
        self.assertIn("## Kept section", result)
        self.assertIn("### Kept answer", result)
        self.assertIn("Joe's words survive.", result)
        self.assertNotIn("####", result)
        self.assertNotIn("turn-1", result)
        self.assertNotIn("Empty answer", result)
        self.assertNotIn("Entirely empty section", result)

    def test_keeps_multiple_sourced_blocks_under_one_answer(self):
        source = """### Summary
#### Problem
One.
#### Response
Two.
"""
        self.assertEqual("### Summary\n\nOne.\n\nTwo.\n", mixdown(source))

    def test_counts_answer_bodies_and_annotates_limits(self):
        source = """### Project Summary
#### Prompt one
One two three.
#### Empty prompt

### Unbounded Field
#### Prompt
Four five.
"""
        self.assertEqual((3, 200), section_counts(source)["Project Summary"])
        annotated = annotate_source(source)
        self.assertIn("<!-- words: 3/200 -->", annotated)
        self.assertIn("<!-- words: 2/— -->", annotated)
        self.assertEqual(annotated, annotate_source(annotated))
        self.assertNotIn("words:", mixdown(annotated))


if __name__ == "__main__":
    unittest.main()
