#!/usr/bin/env python3
"""Mix an evidence-first Mozilla worksheet into submission Markdown.

Every level-four heading is an authoring prompt.  Its non-empty body is kept,
while the prompt itself and empty prompt blocks are removed.  HTML provenance
comments are authoring metadata and are also removed.
"""
from __future__ import annotations

import argparse
import re
from pathlib import Path


PROMPT = re.compile(r"^####(?:\s+.*)?$")
HEADING = re.compile(r"^(#{1,4})\s+")
COMMENT = re.compile(r"<!--.*?-->", re.DOTALL)
WORD = re.compile(r"\b[\w’'-]+\b")
LIMITS = {
    "Proposed Project Title": 10,
    "Your One-Liner": 30,
    "Project Summary": 200,
    "Target Users": 50,
    "Traction to Date": 50,
    "Project Impact": 150,
    "Disruption": 50,
    "Project Milestones": 150,
    "Public Benefit": 150,
    "Most Relevant Professional Experience": 150,
    "Technical Expertise": 100,
    "Your Role in the Field": 150,
    "What's Next?": 150,
    "External Support": 100,
}
COUNT_COMMENT = re.compile(r"\n?<!-- words: \d+/(?:\d+|—) -->\n*")


def mixdown(text: str) -> str:
    text = COMMENT.sub("", text)
    lines = text.splitlines()
    output: list[str] = []
    index = 0
    while index < len(lines):
        if not PROMPT.match(lines[index]):
            output.append(lines[index])
            index += 1
            continue
        index += 1
        body: list[str] = []
        while index < len(lines) and not HEADING.match(lines[index]):
            body.append(lines[index])
            index += 1
        while body and not body[0].strip():
            body.pop(0)
        while body and not body[-1].strip():
            body.pop()
        if body:
            if output and output[-1].strip():
                output.append("")
            output.extend(body)
            output.append("")
    # Remove ordinary headings whose prompt bodies vanished.  Work from the
    # deepest level outward so a parent section with only empty children also
    # disappears.
    for level in range(4, 0, -1):
        index = 0
        while index < len(output):
            match = HEADING.match(output[index])
            if not match or len(match.group(1)) != level:
                index += 1
                continue
            end = index + 1
            while end < len(output):
                next_heading = HEADING.match(output[end])
                if next_heading and len(next_heading.group(1)) <= level:
                    break
                end += 1
            payload = [line for line in output[index + 1:end]
                       if line.strip() and not HEADING.match(line)]
            if payload:
                index = end
            else:
                del output[index:end]
    cleaned = "\n".join(output)
    cleaned = re.sub(r"\n{3,}", "\n\n", cleaned).rstrip() + "\n"
    if re.search(r"^####", cleaned, re.MULTILINE):
        raise ValueError("mixdown retained an authoring prompt")
    return cleaned


def section_counts(text: str) -> dict[str, tuple[int, int | None]]:
    """Count mixed answer words under each level-three application heading."""
    lines = mixdown(text).splitlines()
    counts: dict[str, tuple[int, int | None]] = {}
    for index, line in enumerate(lines):
        if not line.startswith("### ") or line.startswith("#### "):
            continue
        title = line[4:].strip()
        end = index + 1
        while end < len(lines) and not re.match(r"^#{1,3}\s", lines[end]):
            end += 1
        body = "\n".join(lines[index + 1:end])
        body = re.sub(r"\[([^]]+)\]\([^)]+\)", r"\1", body)
        counts[title] = (len(WORD.findall(body)), LIMITS.get(title))
    return counts


def annotate_source(text: str) -> str:
    """Put visible raw-Markdown used/limit receipts under answer headings."""
    text = COUNT_COMMENT.sub("\n", text)
    text = re.sub(r"\n{3,}", "\n\n", text)
    counts = section_counts(text)
    output: list[str] = []
    for line in text.splitlines():
        output.append(line)
        if line.startswith("### ") and not line.startswith("#### "):
            title = line[4:].strip()
            used, limit = counts.get(title, (0, LIMITS.get(title)))
            output.extend(["", f"<!-- words: {used}/{limit if limit is not None else '—'} -->", ""])
    return re.sub(r"\n{3,}", "\n\n", "\n".join(output)).rstrip() + "\n"


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("source", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--annotate-source", action="store_true",
                        help="update used/limit receipts in the worksheet")
    args = parser.parse_args()
    source = args.source.read_text(encoding="utf-8")
    if args.annotate_source:
        source = annotate_source(source)
        args.source.write_text(source, encoding="utf-8")
    result = mixdown(source)
    args.output.write_text(result, encoding="utf-8")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
