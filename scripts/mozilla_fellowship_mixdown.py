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


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("source", type=Path)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    source = args.source.read_text(encoding="utf-8")
    result = mixdown(source)
    args.output.write_text(result, encoding="utf-8")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
