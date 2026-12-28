#!/usr/bin/env python3
"""Report watcher-ingested missions absent from the Emacs highlighter catalogue.

Both inputs are read-only live interfaces.  The workplan request is the same
paged Arxana operation used by futon4a-sessionista.el.  Mission records come
from substrate-2's mission entity index, the store written by the watcher via
``upsert-mission-record!``.
"""

from __future__ import annotations

import argparse
import datetime as dt
import json
import os
import re
import sys
import urllib.error
import urllib.parse
import urllib.request
import uuid


DEFAULT_READY = os.path.join(
    os.environ.get("XDG_RUNTIME_DIR", "/tmp"),
    f"futon4a-workplan-{os.getuid()}",
    "ready.edn",
)
DEFAULT_SUBSTRATE = "http://127.0.0.1:7073/api/alpha/entities"


class ReadFailure(RuntimeError):
    """A live read failed or could not prove that its result was complete."""


def _json_request(url, *, body=None, timeout=15):
    data = None if body is None else json.dumps(body).encode("utf-8")
    request = urllib.request.Request(
        url,
        data=data,
        method="GET" if data is None else "POST",
        headers={"Accept": "application/json", "Content-Type": "application/json"},
    )
    try:
        with urllib.request.urlopen(request, timeout=timeout) as response:
            return json.load(response)
    except (OSError, urllib.error.URLError, json.JSONDecodeError) as error:
        raise ReadFailure(f"read failed for {url}: {error}") from error


def workplan_url_from_ready(path=DEFAULT_READY):
    try:
        with open(path, encoding="utf-8") as stream:
            ready = stream.read()
    except OSError as error:
        raise ReadFailure(f"cannot read workplan ready file {path}: {error}") from error
    match = re.search(r":port\s+(\d+)", ready)
    if not match:
        raise ReadFailure(f"workplan ready file has no :port: {path}")
    return f"http://127.0.0.1:{match.group(1)}/arxana/v1"


def _workplan_envelope(offset, limit):
    return {
        "protocol/version": "arxana.v1",
        "message/id": f"mission-highlight-gap-{uuid.uuid4()}",
        "operation": ":workplan/items",
        "principal/id": "futon4a-demo/emacs",
        "sent-at": dt.datetime.now(dt.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"),
        "body": {"query/offset": offset, "query/limit": limit},
    }


def read_highlighted_missions(url, request_json=None):
    """Read every workplan page and return the mission item IDs."""
    request_json = request_json or _json_request
    offset = 0
    limit = 200  # futon4a-sessionista.el uses this exact page size.
    rows = []
    expected_total = None
    while True:
        envelope = request_json(url, body=_workplan_envelope(offset, limit))
        page = envelope.get("ok") if isinstance(envelope, dict) else None
        if not isinstance(page, dict):
            raise ReadFailure("workplan response has no object-valued 'ok' result")
        items = page.get("items")
        status = page.get("result/status")
        total = page.get("result/total")
        if not isinstance(items, list) or not isinstance(total, int):
            raise ReadFailure("workplan page lacks a list of items or integer total")
        if page.get("query/offset") != offset:
            raise ReadFailure("workplan returned a page at the wrong offset")
        if expected_total is None:
            expected_total = total
        elif total != expected_total:
            raise ReadFailure("workplan total changed during pagination")
        rows.extend(items)
        if status == ":complete":
            if len(rows) != expected_total:
                raise ReadFailure(
                    f"workplan said complete after {len(rows)} of {expected_total} rows"
                )
            break
        if status != ":truncated" or not items:
            raise ReadFailure(f"workplan pagination stopped with status {status!r}")
        offset += len(items)
    return {
        row["item/id"]
        for row in rows
        if isinstance(row, dict)
        and isinstance(row.get("item/id"), str)
        and row["item/id"].startswith("M-")
    }


def read_mission_records(url=DEFAULT_SUBSTRATE, request_json=None):
    """Read canonical mission IDs and provenance paths from substrate-2.

    This matches mission-registry's bounded read (limit 1000, unordered).  A
    response that admits truncation is rejected rather than treated as the
    complete live mission field.
    """
    request_json = request_json or _json_request
    query = urllib.parse.urlencode(
        {"type": "mission", "limit": 1000, "include-total": "false", "ordered": "false"}
    )
    response = request_json(f"{url}?{query}")
    entities = response.get("entities") if isinstance(response, dict) else None
    count = response.get("count") if isinstance(response, dict) else None
    if not isinstance(entities, list):
        raise ReadFailure("substrate response lacks an entity list")
    # With include-total=false the live API returns {"absent":"not-requested"}.
    # An integer, when supplied, must agree with the page.
    if isinstance(count, int) and count != len(entities):
        raise ReadFailure(f"substrate returned {len(entities)} of {count} entities")
    if not isinstance(count, (int, dict)):
        raise ReadFailure("substrate response has no count/truncation witness")
    if response.get("next-cursor") or response.get("truncated") is True or len(entities) >= 1000:
        raise ReadFailure("substrate mission read may be truncated")
    records = {}
    for entity in entities:
        identifier = entity.get("entity/external-id") if isinstance(entity, dict) else None
        # mission-registry/load-missions-from-substrate excludes derived child IDs.
        if isinstance(identifier, str) and identifier.startswith("M-") and "." not in identifier:
            if identifier in records:
                raise ReadFailure(f"duplicate mission record: {identifier}")
            props = entity.get("entity/props")
            path = props.get("provenance/path") if isinstance(props, dict) else None
            records[identifier] = path if isinstance(path, str) else None
    if not records:
        # An empty live mission field is a failed read, never an empty gap.
        raise ReadFailure("substrate returned no mission records")
    return records


def read_ingested_missions(url=DEFAULT_SUBSTRATE, request_json=None):
    """Return the IDs from the same complete mission read."""
    return set(read_mission_records(url, request_json))


def calculate_gap(ingested, highlighted):
    gap = sorted(set(ingested) - set(highlighted))
    return {
        "ingested": len(set(ingested)),
        "highlighted": len(set(highlighted)),
        "gap": len(gap),
        "missions": gap,
    }


def _print_human(result):
    print(f"ingested: {result['ingested']}")
    print(f"highlighted: {result['highlighted']}")
    print(f"gap: {result['gap']}")
    for mission in result["missions"]:
        print(mission)


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--json", action="store_true", help="emit one JSON object")
    parser.add_argument("--ready-file", default=DEFAULT_READY)
    parser.add_argument("--workplan-url", help="override the endpoint discovered from the ready file")
    parser.add_argument("--substrate-url", default=DEFAULT_SUBSTRATE)
    args = parser.parse_args(argv)
    try:
        workplan_url = args.workplan_url or workplan_url_from_ready(args.ready_file)
        highlighted = read_highlighted_missions(workplan_url)
        ingested = read_ingested_missions(args.substrate_url)
        result = calculate_gap(ingested, highlighted)
    except ReadFailure as error:
        print(f"ERROR: {error}", file=sys.stderr)
        return 2
    if args.json:
        print(json.dumps(result, sort_keys=True))
    else:
        _print_human(result)
    return 0 if result["gap"] == 0 else 1


if __name__ == "__main__":
    raise SystemExit(main())
