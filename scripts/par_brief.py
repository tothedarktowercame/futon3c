#!/usr/bin/env python3
"""Write a read-only Peeragogy PAR brief for operator turns in a time window.

The brief reuses :mod:`turn_frames` for 象 parses, 馬 observations, alignment,
ports, and reply alignment.  It makes no model calls and writes only the two
requested output files.
"""

import argparse
import datetime as dt
import glob
import http.client
import json
import os
import re
import sys
import urllib.parse
import urllib.request

import turn_frames


DEFAULT_OUT = os.path.expanduser("~/storage/par/briefs")
MA_BASE = "http://localhost:7070"
POSITIVE_VERDICTS = {"answered", "noted"}
NEGATIVE_VERDICTS = {"not-answered", "deferred", "declined"}
WANT_INTENTS = {"ask-action", "propose"}
# A fragment needs some words to be a want; numbered-list markers ("1.")
# arrive from 象 as fragments of their own.
WORDS_RE = re.compile(r"[^\W\d_]{2,}")
MARK_RE = re.compile(r"^\s*(?:[*-]\s*)?([🔴🟡🟢✅])\s*(.*)$")


def parse_instant(value):
    """Parse an ISO instant, including the store's nanosecond ``Z`` form."""
    if not value:
        return None
    text = str(value).strip()
    if text.endswith("Z"):
        text = text[:-1] + "+00:00"
    match = re.match(r"^(.*?\.)(\d{6})\d+(?=[+-]\d\d:\d\d$)", text)
    if match:
        text = match.group(1) + match.group(2) + text[match.end():]
    value = dt.datetime.fromisoformat(text)
    if value.tzinfo is None:
        value = value.replace(tzinfo=dt.timezone.utc)
    return value.astimezone(dt.timezone.utc)


def iso_z(value):
    return value.astimezone(dt.timezone.utc).isoformat().replace("+00:00", "Z")


def in_window(value, since, until):
    instant = parse_instant(value)
    return instant is not None and since <= instant < until


def fetch_tagged_observations(since, until, base=MA_BASE, page_limit=1000):
    """Read 馬 observations, following the evidence API cursor."""
    rows = []
    params = {"tag": "ma-observation", "limit": str(page_limit),
              "since": iso_z(since), "before": iso_z(until)}
    while True:
        url = base.rstrip("/") + "/api/alpha/evidence?" + urllib.parse.urlencode(params)
        request = urllib.request.Request(url, headers={"Accept": "application/json"})
        with urllib.request.urlopen(request, timeout=turn_frames.FETCH_TIMEOUT) as response:
            page = json.load(response)
        rows.extend(row for row in page.get("entries", [])
                    if in_window(row.get("evidence/at"), since, until))
        cursor = page.get("next-cursor")
        if not cursor:
            return rows
        params["cursor-at"] = cursor["at"]
        params["cursor-id"] = cursor["id"]


def record_sessions(since, until, analysis_dir=turn_frames.ANALYSIS_DIR):
    """Sessions having a locally recorded typed operator turn in the window."""
    sessions = set()
    for path in glob.glob(os.path.join(analysis_dir, "turn-*.json")):
        if not re.fullmatch(r"turn-[^.]+\.json", os.path.basename(path)):
            continue
        try:
            with open(path, encoding="utf-8") as handle:
                record = json.load(handle)
        except (OSError, ValueError, http.client.HTTPException):
            continue
        origin = record.get("origin")
        if isinstance(origin, dict):
            origin = origin.get("kind")
        if (origin not in (None, "operator")
                or record.get("surface") not in (None, "typed")
                or not in_window(record.get("created_at"), since, until)):
            continue
        if record.get("session_id"):
            sessions.add(record["session_id"])
    return sorted(sessions)


def frames_for_window(since, until, ma_rows, base=turn_frames.DEFAULT_BASE,
                      analysis_dir=turn_frames.ANALYSIS_DIR):
    """Build all-session frames through turn_frames' public assembly functions."""
    frames = []
    ma_by_session = {}
    for row in ma_rows:
        ma_by_session.setdefault(row.get("evidence/session-id"), []).append(row)
    for session_id in record_sessions(since, until, analysis_dir):
        analyses = turn_frames.load_analyses(session_id, analysis_dir=analysis_dir)
        try:
            rows = turn_frames.fetch_evidence(session_id, base=base)
        except (OSError, ValueError, http.client.HTTPException):
            rows = turn_frames.rows_from_analyses(analyses, session_id)
        else:
            rows = turn_frames.add_missing_operator_rows(rows, analyses, session_id)
        try:
            readings = turn_frames.fetch_xiang_readings(session_id, base=base)
        except (OSError, ValueError):
            readings = {}
        turn_frames.merge_xiang_readings(analyses, readings, session_id)
        known = {row.get("evidence/id") for row in rows}
        rows.extend(row for row in ma_by_session.get(session_id, [])
                    if row.get("evidence/id") not in known)
        for frame in turn_frames.build_frames(
                rows, analyses, session_id=session_id,
                operator_rules=turn_frames.load_operators()):
            if in_window(frame.get("turn", {}).get("at"), since, until):
                frame.pop("_join", None)
                frames.append(frame)
    return sorted(frames, key=lambda frame: parse_instant(frame["turn"]["at"]))


def observation_lines(observed):
    """Return the marked 馬 lines without paraphrasing them."""
    result = []
    for raw in str((observed or {}).get("observations") or "").splitlines():
        match = MARK_RE.match(raw)
        if match:
            result.append({"mark": match.group(1), "line": raw.strip()})
    return result


def wants_from_frame(frame):
    """One want per 象 ask/propose fragment, retaining Joe's exact text."""
    wants = []
    for fragment in frame.get("parse", {}).get("fragments", []):
        intents = {fragment.get("combined")}
        intents.update(label.get("intent") for label in fragment.get("labels", []))
        intent = next((name for name in ("ask-action", "propose") if name in intents), None)
        if intent and WORDS_RE.search(fragment.get("text") or ""):
            wants.append({"intent": intent, "text": fragment["text"],
                          "sentence": fragment.get("sentence")})
    return wants


def _act_matches(want, act):
    return (act.get("kind") == want["intent"]
            and (act.get("text") == want["text"]
                 or want["text"] in str(act.get("text") or "")
                 or str(act.get("text") or "") in want["text"]))


def classify_want(frame, want):
    """Classify one want; negative/open evidence outranks positive evidence."""
    turn_source = frame["turn"]["evidence_id"]
    negative, positive = [], []
    alignment = frame.get("alignment") or {}
    for act in alignment.get("acts") or []:
        if not _act_matches(want, act):
            continue
        verdict = act.get("verdict")
        evidence = {"kind": "alignment", "verdict": verdict,
                    "source": turn_source, "act": act.get("act")}
        if verdict in POSITIVE_VERDICTS:
            positive.append(evidence)
        elif verdict in NEGATIVE_VERDICTS:
            negative.append(evidence)
    ports = frame.get("ports") or {}
    for item in ports.get("still_open") or []:
        if _act_matches(want, item):
            negative.append({"kind": "still_open", "source": turn_source,
                             "act": item.get("act")})
    for item in ports.get("closed_this_turn") or []:
        if _act_matches(want, item):
            positive.append({"kind": "closed_this_turn", "source": turn_source,
                             "act": item.get("act")})
    if negative:
        return "open", negative
    if positive:
        return "kept", positive
    # A reply that quotes none of the want's words has not acknowledged it.
    # That is weaker than dropped: the work may still have been done.
    # 馬's observation lines do not classify a want: 🔴/🟡/🟢 are Mastra's
    # priorities (🔴 = important), not outcomes, and a ✅ line says which
    # work finished without saying which want it answers. They go to step 3.
    reply = frame.get("reply") or {}
    if want.get("sentence") in set(reply.get("unanswered") or []):
        return "unacknowledged", [{"kind": "reply-unanswered",
                                   "source": reply.get("evidence_id") or turn_source,
                                   "sentence": want.get("sentence")}]
    return "unknown", [{"kind": "no-disposition-record", "source": turn_source}]


def carried_steps(previous_json):
    if not previous_json or not os.path.exists(previous_json):
        return []
    try:
        with open(previous_json, encoding="utf-8") as handle:
            previous = json.load(handle)
    except (OSError, ValueError):
        return []
    result = []
    for item in (previous.get("next_steps")
                 or previous.get("sections", {}).get("next_steps") or []):
        if isinstance(item, dict):
            result.append({**item, "source": item.get("source") or previous_json})
        else:
            result.append({"text": str(item), "source": previous_json})
    return result


def build_brief(frames, since, until, carried=None):
    wants, perspectives = [], []
    by_key = {}
    sessions = set()
    for frame in frames:
        record = frame.get("record") or {}
        session = record.get("session_id") or "(unknown session)"
        agent = record.get("agent_id") or "(unknown agent)"
        sessions.add(session)
        for want in wants_from_frame(frame):
            state, evidence = classify_want(frame, want)
            # The same words sent to the same agent again (a driver loop's
            # stock prompt, a resent request) are one want; the latest
            # sending decides its state and every sending is kept as a source.
            key = (agent, want["text"])
            item = {**want, "state": state, "evidence": evidence,
                    "source": frame["turn"]["evidence_id"],
                    "session": session, "agent": agent,
                    "at": frame["turn"]["at"], "repeats": 1,
                    "sources": [frame["turn"]["evidence_id"]]}
            earlier = by_key.get(key)
            if earlier is None:
                by_key[key] = item
                wants.append(item)
                continue
            earlier["repeats"] += 1
            earlier["sources"].append(item["source"])
            if item["at"] >= earlier["at"]:
                for field in ("state", "evidence", "source", "session", "at"):
                    earlier[field] = item[field]
        observed = frame.get("observed") or {}
        for line in observation_lines(observed):
            perspectives.append({"agent": agent, "session": session,
                                 "turn_source": frame["turn"]["evidence_id"],
                                 "source": observed.get("evidence_id"), **line})
    settle_open_ports(frames, wants)
    order = {"open": 0, "unacknowledged": 1, "unknown": 2, "kept": 3}
    wants.sort(key=lambda item: (order[item["state"]], item["at"], item["source"]))
    counts = {name: sum(item["state"] == name for item in wants)
              for name in order}
    counts.update({"wants": len(wants), "sessions": len(sessions)})
    return {"schema": "par-brief/v1", "since": iso_z(since), "until": iso_z(until),
            "counts": counts, "intentions": wants,
            "carried_from_yesterday": list(carried or []),
            "perspectives": perspectives, "takeaways": [], "next_steps": []}


def settle_open_ports(frames, wants):
    """A port is open in the turn that opens it, so that turn's still_open
    says nothing yet. Judge it by the session's later turns: closed in a
    later turn -> kept; still open in the session's last turn in the window
    -> open; gone without a close -> unknown."""
    by_session = {}
    for frame in sorted(frames, key=lambda f: f["turn"]["at"]):
        session = (frame.get("record") or {}).get("session_id") or "(unknown session)"
        by_session.setdefault(session, []).append(frame)
    for want in wants:
        opened = [e for e in want["evidence"] if e.get("kind") == "still_open"]
        if not opened:
            continue
        acts = {e.get("act") for e in opened if e.get("act")}
        later = [f for f in by_session.get(want["session"], [])
                 if f["turn"]["at"] > want["at"]]
        closed = [(f, item) for f in later
                  for item in (f.get("ports") or {}).get("closed_this_turn") or []
                  if item.get("act") in acts]
        if closed:
            frame, item = closed[0]
            want["state"] = "kept"
            want["evidence"] = [{"kind": "closed_later", "act": item.get("act"),
                                 "source": frame["turn"]["evidence_id"]}]
            continue
        last = later[-1] if later else None
        still = last and any(item.get("act") in acts for item in
                             (last.get("ports") or {}).get("still_open") or [])
        if not later:
            want["state"] = "unknown"
            want["evidence"] = [{"kind": "no-later-turn", "source": want["source"]}]
        elif still:
            want["evidence"] = [{"kind": "still_open_at_window_end", "act": e.get("act"),
                                 "source": last["turn"]["evidence_id"]} for e in opened]
        else:
            want["state"] = "unknown"
            want["evidence"] = [{"kind": "left_ports_without_close",
                                 "source": last["turn"]["evidence_id"]}]


def _source_list(evidence):
    rendered = []
    for item in evidence:
        detail = item.get("kind", "evidence")
        if item.get("verdict"):
            detail += " " + str(item["verdict"])
        if item.get("mark"):
            detail += " " + item["mark"]
        rendered.append("%s [`%s`]" % (detail, item.get("source")))
    return ", ".join(rendered)


def render_markdown(brief):
    lines = ["# Daily PAR brief", "", "Window: `%s` to `%s`" %
             (brief["since"], brief["until"]), "", "## 1. Review the intention", ""]
    carried = brief["carried_from_yesterday"]
    lines.append("### Carried from yesterday")
    lines.append("")
    if carried:
        for item in carried:
            if isinstance(item, dict):
                text, source = item.get("text") or item.get("item"), item.get("source")
            else:
                text, source = str(item), None
            lines.append("- %s%s" % (text, " — source `%s`" % source if source else ""))
    else:
        lines.append("_None recorded._")
    lines.extend(["", "### Wants stated in this window", ""])
    for item in brief["intentions"]:
        repeats = item.get("repeats", 1)
        lines.append('- **%s** — “%s”%s — session `%s`, agent `%s`, %s; source `%s`' %
                     (item["state"], item["text"],
                      " (sent %d times)" % repeats if repeats > 1 else "",
                      item["session"], item["agent"], item["at"], item["source"]))
    if not brief["intentions"]:
        lines.append("_No ask/propose acts found._")
    lines.extend(["", "## 2. What is happening", "", "### Hanging threads", "",
                  "_States come from the record: **open** = still an open port at the "
                  "session's last turn in the window; **unacknowledged** = the reply "
                  "quotes none of its words. Ports are not always closed when work is "
                  "done, so check each against the session before calling it dropped._", ""])
    hanging = [item for item in brief["intentions"] if item["state"] != "kept"]
    for item in hanging:
        lines.append('- **%s:** “%s” — evidence %s' %
                     (item["state"], item["text"], _source_list(item["evidence"])))
    if not hanging:
        lines.append("_None._")
    lines.extend(["", "### Kept", ""])
    kept = [item for item in brief["intentions"] if item["state"] == "kept"]
    for item in kept:
        lines.append('- “%s” — evidence %s' % (item["text"], _source_list(item["evidence"])))
    if not kept:
        lines.append("_None._")
    lines.extend(["", "## 3. Perspectives", ""])
    for item in sorted(brief["perspectives"], key=lambda x: (x["agent"], x["turn_source"], x["line"])):
        lines.append('- `%s` / session `%s`: %s — turn `%s`; observation `%s`' %
                     (item["agent"], item["session"], item["line"],
                      item["turn_source"], item["source"]))
    if not brief["perspectives"]:
        lines.append("_No 馬 observations found._")
    lines.extend(["", "## 4. Takeaways", "", "", "## 5. Next steps", "", ""])
    return "\n".join(lines)


def write_brief(brief, out_dir):
    os.makedirs(out_dir, exist_ok=True)
    day = parse_instant(brief["until"]).date().isoformat()
    stem = os.path.join(out_dir, "par-brief-" + day)
    with open(stem + ".json", "w", encoding="utf-8") as handle:
        json.dump(brief, handle, ensure_ascii=False, indent=2)
        handle.write("\n")
    with open(stem + ".md", "w", encoding="utf-8") as handle:
        handle.write(render_markdown(brief))
    return stem + ".md", stem + ".json"


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--since")
    parser.add_argument("--until")
    parser.add_argument("--out", default=DEFAULT_OUT)
    parser.add_argument("--json", action="store_true", help="also print the brief JSON")
    parser.add_argument("--base", default=turn_frames.DEFAULT_BASE, help=argparse.SUPPRESS)
    parser.add_argument("--ma-base", default=MA_BASE, help=argparse.SUPPRESS)
    args = parser.parse_args(argv)
    until = parse_instant(args.until) if args.until else dt.datetime.now(dt.timezone.utc)
    since = parse_instant(args.since) if args.since else until - dt.timedelta(hours=24)
    if since >= until:
        parser.error("--since must be before --until")
    ma_rows = fetch_tagged_observations(since, until, base=args.ma_base)
    frames = frames_for_window(since, until, ma_rows, base=args.base)
    previous_day = until.date() - dt.timedelta(days=1)
    previous = os.path.join(os.path.expanduser(args.out),
                            "par-brief-%s.json" % previous_day.isoformat())
    brief = build_brief(frames, since, until, carried_steps(previous))
    md_path, json_path = write_brief(brief, os.path.expanduser(args.out))
    print(md_path)
    print(json_path)
    if args.json:
        json.dump(brief, sys.stdout, ensure_ascii=False, indent=2)
        sys.stdout.write("\n")
    return 0


if __name__ == "__main__":
    sys.exit(main())
