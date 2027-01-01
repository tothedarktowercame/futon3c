#!/usr/bin/env python3
"""Follow one operator turn's end-to-end Circus trace (M-winged-serpent T2).

Usage: circus_trace_turn.py TURN-ID [--timeout-s 900] [--poll-s 2]
          [--quiet-s 30] [--base http://localhost:7070]

Polls GET /api/alpha/circus/trace?turn=TURN-ID and prints each new line
once, as a timeline relative to the turn's "recorded" event, so that a
run under compilation-start is recorded by compilation-history as one
compilation per turn (the way the War Machine records its clicks).

Settle rule (decided from the live 2027-01-01 data): a turn is settled
when EITHER the trace carries the turn's "settled" event (fired by
turn-service when the settle-evidence packet completes), OR the turn
record at GET /api/alpha/xiang/turns/TURN-ID shows analysis_status
"analyzed" AND a happened_summary (the packet's two ingredients; on
turn-Yqkgvu both were present before its settled event line landed) —
AND THEN no new trace line arrives for --quiet-s seconds, so trailing
spans (猴's feedback write, 蜴's pass, 狗's use check) are printed too.

Exit code: 0 = settled with no failed span; 1 = settled with at least
one failed span; 2 = --timeout-s elapsed first.

Python stdlib only; read-only against the JVM.
"""

import argparse
import json
import sys
import time
import urllib.request
import urllib.error
from datetime import datetime, timezone

GLYPHS = {"lu": "驴", "dog": "狗", "ma": "馬", "hou": "猴",
          "serpent": "蜴", "xiang": "象"}


def parse_ts(s):
    """ISO-8601 UTC millisecond timestamp -> epoch seconds (float)."""
    return datetime.strptime(s, "%Y-%m-%dT%H:%M:%S.%fZ").replace(
        tzinfo=timezone.utc).timestamp()


def line_time(line):
    return line.get("at") or line.get("start") or line.get("end")


def get_json(url, timeout=10):
    try:
        with urllib.request.urlopen(url, timeout=timeout) as r:
            return json.load(r)
    except (urllib.error.URLError, urllib.error.HTTPError, ValueError,
            OSError):
        return None


def fetch_lines(base, turn_id):
    body = get_json(f"{base}/api/alpha/circus/trace?turn={turn_id}")
    if isinstance(body, dict) and isinstance(body.get("lines"), list):
        return body["lines"]
    return []


def record_terminal(base, turn_id):
    """True when the turn record has both settle-packet ingredients."""
    body = get_json(f"{base}/api/alpha/xiang/turns/{turn_id}")
    if not isinstance(body, dict) or not isinstance(body.get("record"), dict):
        return False, None
    record = body["record"]
    terminal = (record.get("analysis_status") == "analyzed"
                and bool(record.get("happened_summary")))
    return terminal, record


def format_line(line, zero):
    t = line_time(line)
    rel = (parse_ts(t) - zero) if (t and zero is not None) else 0.0
    if line.get("kind") == "event":
        return f"+{rel:.1f}s  event {line.get('event')}"
    animal = line.get("animal") or "?"
    glyph = GLYPHS.get(animal, animal)
    outcome = line.get("outcome") or "?"
    ms = line.get("ms") or 0
    detail = line.get("detail") or {}
    fields = " ".join(
        f"{k}={v}" for k, v in detail.items() if v is not None)
    out = f"+{rel:.1f}s  {glyph}  {outcome:<7} {ms / 1000:6.1f}s"
    if fields:
        out += f"  {fields}"
    if outcome == "failed" and line.get("failure"):
        out += f"  failure: {line['failure']}"
    return out


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("turn_id")
    ap.add_argument("--timeout-s", type=float, default=900)
    ap.add_argument("--poll-s", type=float, default=2)
    ap.add_argument("--quiet-s", type=float, default=30)
    ap.add_argument("--base", default="http://localhost:7070")
    args = ap.parse_args(argv)

    started = time.monotonic()
    deadline = started + args.timeout_s
    seen = set()            # raw json of lines already printed
    order = []              # printed lines, in print order
    zero = None             # epoch of the "recorded" event
    settle_at = None        # monotonic time the settle condition first held
    last_new = started      # monotonic time the last new line was printed
    record = None
    failed = []

    while True:
        lines = fetch_lines(args.base, args.turn_id)
        new = [l for l in lines if json.dumps(l, sort_keys=True) not in seen]
        if new:
            last_new = time.monotonic()
            if zero is None:
                for l in new:
                    if l.get("kind") == "event" and l.get("event") == "recorded":
                        zero = parse_ts(l["at"])
                        break
                if zero is None:
                    t = line_time(new[0])
                    zero = parse_ts(t) if t else time.time()
            for l in new:
                seen.add(json.dumps(l, sort_keys=True))
                order.append(l)
                print(format_line(l, zero), flush=True)

        settled = any(l.get("kind") == "event" and l.get("event") == "settled"
                      for l in order)
        if not settled:
            terminal, record = record_terminal(args.base, args.turn_id)
            settled = terminal
        elif record is None:
            _, record = record_terminal(args.base, args.turn_id)
        if settled and settle_at is None:
            settle_at = time.monotonic()

        now = time.monotonic()
        if settled and now - last_new >= args.quiet_s:
            break
        if now >= deadline:
            print(f"summary: TIMEOUT after {args.timeout_s:.0f}s "
                  f"({len(order)} lines)", flush=True)
            return 2
        time.sleep(min(args.poll_s, max(0.05, deadline - now)))

    failed = [l for l in order
              if l.get("kind") == "span" and l.get("outcome") == "failed"]
    spans = [l for l in order if l.get("kind") == "span"]
    first_t = next((line_time(l) for l in order if line_time(l)), None)
    last_t = next((line_time(l) for l in reversed(order) if line_time(l)), None)
    e2e = (parse_ts(last_t) - parse_ts(first_t)) if (first_t and last_t) else 0.0
    print(f"summary: end-to-end {e2e:.1f}s over {len(order)} lines "
          f"({len(spans)} spans)", flush=True)
    by_animal = {}
    for l in spans:
        a = l.get("animal") or "?"
        n, ms, fails = by_animal.get(a, (0, 0, 0))
        by_animal[a] = (n + 1, ms + (l.get("ms") or 0),
                        fails + (1 if l.get("outcome") == "failed" else 0))
    for a, (n, ms, fails) in sorted(by_animal.items()):
        glyph = GLYPHS.get(a, a)
        state = "ok" if fails == 0 else f"{fails} FAILED"
        print(f"summary: {glyph} {a} x{n} {ms}ms {state}", flush=True)
    for l in failed:
        print(f"summary: FAILED {l.get('animal')}: {l.get('failure')}",
              flush=True)
    if not failed:
        print("summary: no failed spans", flush=True)
    vote = (record or {}).get("pattern_use")
    if isinstance(vote, dict) and vote.get("outcome"):
        print(f"summary: vote outcome={vote.get('outcome')} "
              f"pattern={vote.get('pattern')} "
              f"pick_source={vote.get('pick_source')}", flush=True)
    else:
        print("summary: no pattern_use vote on record", flush=True)
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
