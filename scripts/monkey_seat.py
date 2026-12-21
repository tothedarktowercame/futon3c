#!/usr/bin/env python3
"""Prepare or register a local Codex-backed operator-focus reader seat."""

from __future__ import annotations

import argparse
import json
import sys
import urllib.error
import urllib.parse
import urllib.request


TIER_MODELS = {
    "terra": "gpt-6.1-terra",
    "sol": "gpt-6.2-sol",
}


def registration_body(agent_id: str, model: str) -> dict:
    return {
        "agent-id": agent_id,
        "type": "codex",
        "model": model,
        "sandbox": "read-only",
        "approval-policy": "never",
        "metadata": {"role": "operator-focus-reader"},
    }


def http_json(method: str, url: str, body: dict | None = None) -> tuple[int, dict]:
    encoded = None if body is None else json.dumps(body).encode("utf-8")
    request = urllib.request.Request(
        url, data=encoded, method=method,
        headers={"Content-Type": "application/json", "Accept": "application/json"},
    )
    try:
        with urllib.request.urlopen(request) as response:
            return response.status, json.loads(response.read().decode("utf-8"))
    except urllib.error.HTTPError as error:
        raw = error.read().decode("utf-8")
        try:
            payload = json.loads(raw)
        except json.JSONDecodeError:
            payload = {"message": raw}
        return error.code, payload


def existing_identity(payload: dict) -> tuple[str | None, str | None]:
    agent = payload.get("agent", payload)
    metadata = agent.get("metadata", agent.get("agent/metadata", {})) or {}
    agent_type = agent.get("type", agent.get("agent/type"))
    if isinstance(agent_type, str):
        agent_type = agent_type.removeprefix(":")
    model = metadata.get("model", agent.get("model"))
    return agent_type, model


def parser() -> argparse.ArgumentParser:
    result = argparse.ArgumentParser(
        description="Register a read-only local Codex seat for operator focus")
    result.add_argument("--id", default="猴-1", dest="agent_id")
    result.add_argument("--agency", default="http://127.0.0.1:7070")
    result.add_argument("--tier", choices=sorted(TIER_MODELS), default="terra")
    result.add_argument("--model", help="override the model selected by --tier")
    result.add_argument("--apply", action="store_true", help="contact Agency and register")
    result.add_argument("--replace", action="store_true",
                        help="replace an existing seat whose type or model differs")
    return result


def run(argv=None, *, request_fn=http_json, stdout=sys.stdout, stderr=sys.stderr) -> int:
    args = parser().parse_args(argv)
    model = args.model or TIER_MODELS[args.tier]
    body = registration_body(args.agent_id, model)
    restore_url = args.agency.rstrip("/") + "/api/alpha/agents/restore"
    if not args.apply:
        print(json.dumps({"method": "POST", "url": restore_url, "body": body},
                         ensure_ascii=False, sort_keys=True), file=stdout)
        return 0

    agent_url = (args.agency.rstrip("/") + "/api/alpha/agents/" +
                 urllib.parse.quote(args.agent_id, safe=""))
    status, existing = request_fn("GET", agent_url, None)
    if status == 200:
        existing_type, existing_model = existing_identity(existing)
        mismatch = existing_type != "codex" or existing_model != model
        if mismatch and not args.replace:
            print((f"refusing to replace {args.agent_id}: existing type/model is "
                   f"{existing_type!r}/{existing_model!r}; use --replace"), file=stderr)
            return 2
        if not mismatch:
            print(json.dumps({"ok": True, "action": "already-matching",
                              "agent-id": args.agent_id, "model": model},
                             ensure_ascii=False, sort_keys=True), file=stdout)
            return 0
    elif status != 404:
        print(f"could not inspect {args.agent_id}: HTTP {status}: {existing}", file=stderr)
        return 1

    status, response = request_fn("POST", restore_url, body)
    print(json.dumps(response, ensure_ascii=False, sort_keys=True), file=stdout)
    return 0 if 200 <= status < 300 else 1


if __name__ == "__main__":
    raise SystemExit(run())
