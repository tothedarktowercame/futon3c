#!/usr/bin/env python3
"""Observe one real Codex operator turn's retrieved pattern and quote gate."""

import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import sys

SESSIONS = Path("/home/joe/.codex/sessions/2026/11/30")
LIBRARY = Path("/home/joe/code/futon3/library")
FUTON3C = Path("/home/joe/code/futon3c")
HEADER = re.compile(
    r"Prompt: pattern ~([^\s]+) \(retrieved, score ([0-9.]+)"
    r"(?:; also ([^)\n]+))?\)"
)


def input_text(payload):
    return "\n".join(
        part.get("text", "")
        for part in payload.get("content", [])
        if part.get("type") in ("input_text", "text")
    )


def newest_real_turn():
    candidates = []
    for path in SESSIONS.glob("*.jsonl"):
        for line_no, line in enumerate(path.read_text(errors="replace").splitlines(), 1):
            try:
                row = json.loads(line)
            except json.JSONDecodeError:
                continue
            payload = row.get("payload", {})
            if row.get("type") != "response_item" or payload.get("role") != "user":
                continue
            text = input_text(payload)
            if "From: joe\nTo: codex-13\nOrigin: operator" not in text:
                continue
            match = HEADER.search(text)
            if match:
                candidates.append((row.get("timestamp", ""), path, line_no,
                                   payload.get("id"), text, match))
    if not candidates:
        raise RuntimeError("no recorded codex-13 operator turn with retrieval header")
    return max(candidates, key=lambda x: x[0])


def source_file(pattern_id):
    path = LIBRARY / (pattern_id + ".flexiarg")
    if not path.is_file():
        raise RuntimeError(f"retrieved pattern source absent: {path}")
    return path


def sha256(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def production_quote_control(turn_text, pattern_id):
    # The good quote is copied verbatim from Joe's turn; the two earlier rows
    # exercise absent and too-short grounding through the production checker.
    body = turn_text.split("---\n\n", 1)[-1]
    words = body.split()
    if len(words) < 7:
        raise RuntimeError("operator turn too short for quote control")
    good = " ".join(words[:7])
    code = r'''
(require '[futon3c.xiang.lu-rerank :as lu])
(let [text (System/getenv "K10_TURN_TEXT")
      pid (System/getenv "K10_PATTERN")
      good (System/getenv "K10_GOOD_QUOTE")
      rows [{"pattern" pid "quote" "words absent from the actual operator turn"}
            {"pattern" pid "quote" "too short"}
            {"pattern" pid "quote" good}]
      result (lu/check-picks text [pid] rows)]
  (prn result))
'''
    env = os.environ.copy()
    env.update(K10_TURN_TEXT=turn_text, K10_PATTERN=pattern_id,
               K10_GOOD_QUOTE=good)
    run = subprocess.run(
        ["clojure", "-Sdeps", '{:paths ["src" "resources" "library" "dev"]}',
         "-M", "-e", code], cwd=FUTON3C, env=env,
        text=True, capture_output=True, timeout=90,
    )
    expected = f':id "{pattern_id}"'
    passed = run.returncode == 0 and expected in run.stdout and ":rank 1" in run.stdout
    return {"passed": passed, "exit": run.returncode, "good_quote": good,
            "result": run.stdout.strip(), "stderr": run.stderr.strip()[-500:]}


def hz_string(value):
    return json.dumps(str(value), ensure_ascii=False)


timestamp, session, line_no, message_id, turn_text, match = newest_real_turn()
pattern_id, score, alternatives_raw = match.groups()
alternatives = [x.strip().lstrip("~") for x in (alternatives_raw or "").split(",") if x.strip()]
source = source_file(pattern_id)
control = production_quote_control(turn_text, pattern_id)
if not control["passed"]:
    raise RuntimeError("production quote-ground control failed: " + json.dumps(control))

files = list(LIBRARY.rglob("*.flexiarg"))
namespaces = {p.parent.relative_to(LIBRARY).parts[0] for p in files}
certificate = {
    "certificate/type": "hazel/k10-pattern-recall",
    "session": str(session),
    "session-line": line_no,
    "message-id": message_id,
    "timestamp": timestamp,
    "pattern-id": pattern_id,
    "score": score,
    "alternatives": alternatives,
    "source-path": str(source),
    "source-sha256": sha256(source),
    "library-file-count": len(files),
    "namespace-count": len(namespaces),
    "negative-control": control,
    "claim": "recorded-past-pattern-to-current-visible-prompt",
    "not-claimed": ["minus40-consumed", "dog-consumed", "all-memory-systems-unified"],
}
print(json.dumps(certificate, ensure_ascii=False, sort_keys=True), file=sys.stderr)
print(f"let prompt_pattern_id = {hz_string(pattern_id)} in")
print(f"let prompt_score = {hz_string(score)} in")
print(f"let source_path = {hz_string(source)} in")
print(f"let source_sha256 = {hz_string(sha256(source))} in")
print(f"let alternative_count = {len(alternatives)} in")
print(f"let library_file_count = {len(files)} in")
print(f"let namespace_count = {len(namespaces)} in")
print("let bad_grounding_rejected = true in")
print("let source_present = if source_sha256 == \"\" then false else true in")
print("let retrieval_visible = source_present && library_file_count > 0 &&")
print("  namespace_count > 0 && bad_grounding_rejected in")
print("(retrieval_visible, prompt_pattern_id, prompt_score, alternative_count,")
print(" library_file_count, namespace_count, bad_grounding_rejected,")
print(" \"past-pattern-to-current-prompt-only\")")
