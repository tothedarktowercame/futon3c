"""Export an address-only graph over marked spans of the shipped public story.js."""
import hashlib
import json
from pathlib import Path
import re
import sys


def export(output):
    data = (output / "story.js").read_bytes()
    source = data.decode("utf-8")
    revision = hashlib.sha256(data).hexdigest()
    spans = {}
    for name in ("explanation", "picker", "caller"):
        begin = list(re.finditer(rf"^// codereading:begin {name}\n", source, re.M))
        end = list(re.finditer(rf"^// codereading:end {name}$", source, re.M))
        if len(begin) != 1 or len(end) != 1 or begin[0].end() >= end[0].start():
            raise ValueError(f"Expected exactly one nonempty {name} region in story.js")
        spans[name] = [begin[0].end(), end[0].start()]
    if any(left[1] > right[0] for left, right in zip(spans.values(), list(spans.values())[1:])):
        raise ValueError("Expected non-overlapping regions in explanation, picker, caller order")
    # These are authored links, not claims of a whole-program analyzer.
    edges = [
        {"id": "scene-doc", "type": "documents", "from": "explanation", "to": "picker"},
        {"id": "scene-call", "type": "calls", "from": "caller", "to": "picker"},
    ]
    graph = {"path": "story.js", "revision": revision, "source": source, "spans": spans, "edges": edges}
    (output / "reading-source.js").write_text(
        "// Generated from the installed story.js; do not edit.\nexport default "
        + json.dumps(graph, ensure_ascii=True) + ";\n", encoding="utf-8"
    )


if __name__ == "__main__":
    export(Path(sys.argv[1]))
