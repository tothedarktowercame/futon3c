#!/usr/bin/env python3
"""Expose an existing minus40 retrieval as a Hazel room observation."""

from __future__ import annotations

import argparse
import datetime as dt
import importlib.util
import json
import os
import sys

M40_PATH = "/home/joe/code/minus40/scripts/m40.py"
NEGATIVE_QUERY = "hazel-minus40-negative-control-7e64d8d1"


def load_m40():
    spec = importlib.util.spec_from_file_location("minus40_client", M40_PATH)
    if spec is None or spec.loader is None:
        raise RuntimeError(f"cannot load minus40 client: {M40_PATH}")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def hz_string(value: str) -> str:
    return '"' + value.replace("\\", "\\\\").replace('"', '\\"') + '"'


def retrieve(m40, terms: list[str], limit: int) -> tuple[dict, list[dict]]:
    response = m40.text_search(" ".join(terms), limit=max(limit * 4, 20))
    groups, _ = m40.find(response.get("results", []), terms)
    return response, groups[:limit]


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("terms", nargs="+", help="room-relative minus40 terms")
    parser.add_argument("--limit", type=int, default=5)
    args = parser.parse_args()

    m40 = load_m40()
    response, groups = retrieve(m40, args.terms, args.limit)
    negative_response, negative_groups = retrieve(m40, [NEGATIVE_QUERY], 1)
    if negative_groups:
        raise SystemExit("negative control failed: impossible query returned a memory")

    memory_ids = [group["memory"] for group in groups]
    certificate = {
        "certificate/type": "hazel/minus40-room-retrieval",
        "retrieved-at": dt.datetime.now(dt.timezone.utc).isoformat(),
        "query-terms": args.terms,
        "minus40-client": M40_PATH,
        "minus40-base": m40.BASE,
        "index-as-of": response.get("index-as-of"),
        "checked-by-store": response.get("checked", 0),
        "memory-ids": memory_ids,
        "memories": groups,
        "semantics": "retrieved-memory-is-a-lead-not-a-world-fact",
        "negative-control": {
            "query": NEGATIVE_QUERY,
            "memory-count": len(negative_groups),
            "index-as-of": negative_response.get("index-as-of"),
        },
    }

    joined_ids = " | ".join(memory_ids)
    print(f"let minus40_reached = {str(bool(response.get('index-as-of'))).lower()} in")
    print(f"let memory_count = {len(memory_ids)} in")
    print(f"let memory_ids = {hz_string(joined_ids)} in")
    print(f"let negative_control_empty = {str(not negative_groups).lower()} in")
    print("let epistemic_status = "
          + hz_string("retrieved-memory-is-a-lead-not-a-world-fact") + " in")
    print("(minus40_reached, memory_count, memory_ids, "
          "negative_control_empty, epistemic_status)")
    json.dump(certificate, sys.stderr, indent=1)
    print(file=sys.stderr)


if __name__ == "__main__":
    main()
