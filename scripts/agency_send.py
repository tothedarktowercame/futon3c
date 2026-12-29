#!/usr/bin/env python3
"""Robust client for Agency bell / whistle — reads the prompt from STDIN.

The inline-curl form (`curl -d '{"prompt":"...don't..."}'`) breaks on apostrophes,
parens, and unicode because the shell mangles the single-quoted payload. This reads
the prompt from stdin and JSON-encodes it in-process, so a quoted heredoc is safe
for ANY characters:

    python3 futon3c/scripts/agency_send.py --to codex-3 --kind whistle <<'EOF'
    Anything goes here — apostrophes (don't), parens (f), unicode μ/κ/β/≥, newlines.
    EOF

--kind bell    -> POST /api/alpha/bell    (async, 202 + job-id)
--kind whistle -> POST /api/alpha/whistle (blocking, terminal JSON)
--type query   -> typed bell performative when FUTON3C_TYPED_BELLS is enabled
--ref ask-...  -> ArSE thread / referent for answer or routed query
--dry-run prints the payload instead of sending.
"""
import os, re, sys, json, argparse, time, urllib.request

from tmp_pressure import tmp_pressure_warning

ap = argparse.ArgumentParser()
ap.add_argument("--to", help="recipient agent-id")
ap.add_argument("--from", dest="frm", help="sender agent-id (recorded as the mesh edge's caller; "
                                           "enables mesh_trace + auto-bellback routing)")
ap.add_argument("--kind", choices=["bell", "whistle"], default="bell")
ap.add_argument("--base", default="http://127.0.0.1:7070")  # IPv4: localhost may be ::1
ap.add_argument("--type", choices=["query", "answer", "assert", "challenge", "agree",
                                   "define", "retract", "suggest", "request"],
                help="typed-bell performative; server accepts it only when FUTON3C_TYPED_BELLS is on")
ap.add_argument("--ref", help="typed-bell referent, usually an ArSE thread id")
ap.add_argument("--mission", help="mission-id this dispatch works on; the server clocks the "
                "recipient's session to it (durable lineage, http.clj clock-dispatch!) so the "
                "agent appears on the live EFE map without a manual clock-in")
ap.add_argument("--requisition", metavar='"M-foo — purpose"',
                help="requisition line for Kimi seats: a mission, excursion or ticket "
                "(M-*, E-*, T-*) and a one-line purpose. Written into the prompt as "
                "'Requisition: ...'; Kimi seats refuse calls without one and clear "
                "their conversation when the target changes. An M-* target also "
                "clocks the recipient like --mission.")
ap.add_argument("--mode", choices=["work", "brief"],
                help="explicit invoke-job mode; when omitted the server retains its legacy "
                     "prompt-text classification fallback")
ap.add_argument("--note", action="store_true",
                help="hold this no-reply bell for the recipient's next turn")
ap.add_argument("--park", action="store_true",
                help="after a bell, park the sender's turn on the returned job-id")
ap.add_argument("--park-deadline", type=int, default=2700,
                help="seconds from now before the park deadline fires (default: 2700)")
ap.add_argument("--park-payload",
                help="continuation payload for /api/alpha/park")
ap.add_argument("--surface", default="emacs-repl",
                help="park surface to resume on (default: emacs-repl)")
# Bells carry substantial handoffs under the coding-handoff protocol, and the
# server's former 1800000 (30 min) cap discarded the result rather than harvesting it:
# the job goes state=failed with an empty result and the work is left uncommitted
# in the working tree, invisible unless someone goes looking. That has now cost
# four handoffs (see README-agency-cap.md). Making the generous value the DEFAULT
# rather than an opt-in flag is what closes it: a fix you must remember to pass,
# on every call, is not a fix.
#
# Whistles are synchronous and a caller is blocked on them, so they keep the
# server default.
BELL_DEFAULT_TIMEOUT_MS = 4 * 60 * 60 * 1000   # 4 hours

ap.add_argument("--timeout-ms", type=int,
                help="invoke timeout in ms. Defaults to %d (%d min) for --kind bell, "
                     "which is deliberately far above the server's 3600000 (60 min): "
                     "until the supervised-overrun fix reaches the codex relay route, "
                     "a turn hitting the cap is abandoned as state=failed and its "
                     "result is lost. Pass 0 to defer to the server default."
                     % (BELL_DEFAULT_TIMEOUT_MS, BELL_DEFAULT_TIMEOUT_MS // 60000))
ap.add_argument("--cascade", metavar="PATH",
                help="a pattern cascade (S-expression) to carry as the bell's body, "
                     "per library/象/言即行: the illocutionary type rides on the "
                     "envelope (--type) and the content rides in the cascade. It is "
                     "linted before send -- every pattern id must resolve to a file "
                     "and every hole must be typed -- and an invalid cascade is "
                     "REFUSED here rather than delivered for the receiver to guess at. "
                     "Prose on stdin becomes context beneath it, and may be empty.")
ap.add_argument("--dry-run", action="store_true", help="print payload, do not send")
ap.add_argument("--close-order", metavar="ID",
                help="close a work order instead of sending a bell")
ap.add_argument("--reason", help="reason for --close-order")
ap.add_argument("--warrant", action="append", metavar="ENTRY_ID:NAMESPACE:LANE:BASE_SHA",
                help="test-registry warrant riding this handoff (repeatable). "
                     "LANE is routine|pre-push|invariant; BASE_SHA is 7-40 hex. "
                     "The server renders these into the delivered turn and records "
                     "the warrant status on the coordination edge.")
a = ap.parse_args()

if a.note and a.park:
    ap.error("--note cannot be combined with --park")
if a.note and a.kind != "bell":
    ap.error("--note requires --kind bell")

if a.close_order:
    if not a.frm or not a.reason:
        sys.exit("agency_send: --close-order requires --from and --reason")
elif not a.to:
    sys.exit("agency_send: --to is required unless --close-order is used")

prompt = sys.stdin.read()

if a.close_order:
    body = {"by": a.frm, "reason": a.reason}
    if a.dry_run:
        print(json.dumps(body))
        sys.exit(0)
    req = urllib.request.Request(
        f"{a.base}/api/alpha/work-orders/{a.close_order}/close",
        data=json.dumps(body).encode(), headers={"Content-Type": "application/json"},
        method="POST")
    print(urllib.request.urlopen(req).read().decode())
    sys.exit(0)

CASCADE_HEADER = (
    "This dispatch carries a PATTERN CASCADE, not prose instructions.\n"
    "Read it as library/象/言即行 specifies: the illocutionary type is on the\n"
    "envelope (type=%s), and what to do is the cascade below. Every id in it\n"
    "resolves to /home/joe/code/futon3/library/<id>.flexiarg -- read the ones\n"
    "you act on. A (join ...) is ONE move made of several patterns, not a\n"
    "sequence. A HOLE is a place the library cannot name yet: do not guess a\n"
    "nearby pattern, and do not stop -- record it and carry on.\n"
    "If the cascade does not determine an action, bell %s back with a typed\n"
    "refusal naming which part underdetermined it, per\n"
    "library/translation/route-the-untranslatable. Do not improvise.\n")

cascade = None
if a.cascade:
    try:
        cascade = open(a.cascade, encoding="utf-8").read().strip()
    except OSError as e:
        sys.exit(f"agency_send: cannot read cascade {a.cascade}: {e}")
    if not cascade:
        sys.exit(f"agency_send: cascade {a.cascade} is empty")
    sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
    try:
        import xlate
    except ImportError as e:
        sys.exit(f"agency_send: cannot load the cascade linter (xlate.py): {e}")
    problems, stats = xlate.lint_text(cascade)
    if problems:
        # 言即行's own rule, applied to itself: a dispatch whose body cannot be
        # acted on refuses at the sender rather than arriving for the receiver
        # to guess at.
        print("agency_send: REFUSED -- the cascade does not lint:", file=sys.stderr)
        for p in problems:
            print(f"  {p}", file=sys.stderr)
        sys.exit(2)
    print(f"agency_send: cascade ok -- {len(stats['cited'])} cited ids, "
          f"{len(stats['candidates'])} candidates, {len(stats['holes'])} holes",
          file=sys.stderr)
    prompt = (CASCADE_HEADER % (a.type or "request", a.frm or "the caller")
              + "\n--- CASCADE ---\n" + cascade + "\n--- END CASCADE ---\n"
              + (("\nContext from the caller:\n" + prompt.strip() + "\n")
                 if prompt.strip() else ""))

if not prompt.strip():
    sys.exit("agency_send: empty prompt on stdin (and no --cascade)")

# Loud-failure for the load-bearing mesh edge (M-agency-hardening): a bell
# without --from logs as 'http-caller' with NO mesh edge, so auto-bellback has
# no recipient and the reply silently can't route back. Surface it at send time.
if a.park and a.kind != "bell":
    sys.exit("agency_send: --park is only valid with --kind bell")

if a.mode and a.kind != "bell":
    sys.exit("agency_send: --mode is only valid with --kind bell")

def buffer_surface(surface):
    """Mirror of `buffer-surface?` in src/futon3c/transport/http.clj: a surface whose
    resume is delivered to a polling REPL buffer rather than run server-side."""
    return str(surface or "").startswith("emacs")


# Two lanes, two very different stories, so say only the one that applies.
# Printing the CLI hazard at every --park startled agents on Emacs REPL seats,
# for whom parking is the ordinary, supported path (Joe, 2026-08-22).
PARK_BUFFER_NOTE = (
    "agency_send: --park on the buffer lane (surface=%s). This is the normal path:\n"
    "  your resume is queued to the ready-inbox and delivered by the poller into your\n"
    "  REPL buffer, in place, as one turn. Nothing further to do.\n"
    "  Caveat: if no REPL buffer is polling for you when the join completes, the resume\n"
    "  is assembled and then dropped -- the job-id below stays your fallback.")

PARK_CLI_NOTE = (
    "agency_send: WARNING -- --park with surface=%s is NOT a buffer surface, so Agency\n"
    "  delivers the resume headlessly by running `claude --print --resume <session-id>`\n"
    "  -- a SECOND process sharing your session id, which BIFURCATES a live conversation.\n"
    "  That is the hazard 'agent identity is singular' exists to prevent.\n"
    "  If you are an interactive CLI seat: DO NOT PARK. You have your own resume\n"
    "  capability; poll the job yourself at GET /api/alpha/invoke/jobs/<job-id>.\n"
    "  If you are an Emacs REPL seat, pass --surface emacs-repl (the default).\n"
    "  See futon3c/README-park.md.")


if a.park and not a.frm:
    sys.exit("agency_send: --park requires --from <id> so the sender's session can be parked")

if not a.frm:
    print("agency_send: WARNING — no --from <id>. This bell logs as 'http-caller' "
          "with NO mesh edge; auto-bellback cannot route a reply back to you. "
          "Pass --from <your-id>.", file=sys.stderr)

if a.park:
    note = PARK_BUFFER_NOTE if buffer_surface(a.surface) else PARK_CLI_NOTE
    print(note % a.surface, file=sys.stderr)

if a.requisition:
    req = a.requisition.strip()
    parts = req.split(None, 1)
    purpose = re.sub(r"^(—|–|--|-)\s*", "", parts[1]).strip() if len(parts) > 1 else ""
    if not (re.fullmatch(r"[MET]-[^\W_][\w.-]*", parts[0]) and purpose):
        sys.exit('--requisition must look like "M-foo — purpose" (M-*, E-* or T-*)')
    prompt = "Requisition: " + req + "\n\n" + prompt

body = {"agent-id": a.to, "prompt": prompt}
if a.note:
    body["note"] = True
if cascade:
    # The body of the record, not only of the prompt: a cascade is the thing
    # that was said, and a job whose cascade is only inside a rendered prompt
    # cannot be re-linted later.
    body["cascade"] = cascade
if a.warrant:
    warrants = []
    for spec in a.warrant:
        parts = spec.split(":")
        if len(parts) != 4:
            sys.exit(f"agency_send: --warrant must be ENTRY_ID:NAMESPACE:LANE:BASE_SHA (got {spec!r})")
        entry_id, namespace, lane, base_sha = parts
        if lane not in ("routine", "pre-push", "invariant"):
            sys.exit(f"agency_send: --warrant LANE must be routine|pre-push|invariant (got {lane!r})")
        warrants.append({"entry-id": entry_id, "namespace": namespace,
                          "lane": lane, "base-sha": base_sha})
    body["warrants"] = warrants
if a.frm:
    body["caller"] = a.frm
if a.type:
    body["type"] = a.type
if a.ref:
    body["ref"] = a.ref
if a.mission:
    body["mission-id"] = a.mission
if a.requisition:
    req_target = a.requisition.split()[0]
    if a.mission is None and req_target.startswith("M-"):
        body["mission-id"] = req_target
if a.mode:
    body["mode"] = a.mode
# Explicit --timeout-ms always wins; 0 means "defer to the server default".
if a.timeout_ms:
    body["timeout-ms"] = a.timeout_ms
elif a.timeout_ms is None and a.kind == "bell":
    body["timeout-ms"] = BELL_DEFAULT_TIMEOUT_MS
payload = json.dumps(body)


def get_json(url):
    return json.loads(urllib.request.urlopen(url).read().decode())


def post_json(url, obj):
    req = urllib.request.Request(url,
                                 data=json.dumps(obj).encode(),
                                 headers={"Content-Type": "application/json"})
    raw = urllib.request.urlopen(req).read().decode()
    return raw, json.loads(raw)


def resolve_session_id(base, agent_id):
    agents = get_json(f"{base}/api/alpha/agents")
    agent = (agents.get("agents") or {}).get(agent_id)
    if not agent:
        sys.exit(f"agency_send: --park could not find sender agent in registry: {agent_id}")
    session_id = agent.get("session-id")
    if not session_id:
        sys.exit(f"agency_send: --park sender has no session-id: {agent_id}")
    return session_id


def job_id_from_response(resp):
    job_id = resp.get("job-id") or resp.get("job_id")
    if not job_id:
        sys.exit("agency_send: --park could not parse job-id from bell response")
    return job_id


def park_body_for(job_id, session_id):
    deadline_ms = int((time.time() + a.park_deadline) * 1000)
    return {
        "agent": a.frm,
        "session": session_id,
        "surface": a.surface,
        "mode": "background",
        "awaiting": [job_id],
        "deadline-ms": deadline_ms,
        "payload": a.park_payload or
        f"review {a.to}'s reply to this dispatch per the coding-handoff protocol",
    }


if a.dry_run:
    print(payload)
    if a.park:
        session = f"<resolved-session-id-for-{a.frm}>"
        print(json.dumps(park_body_for("<bell-job-id>", session)))
    sys.exit(0)

warning = tmp_pressure_warning()
if warning:
    print(f"agency_send: {warning}", file=sys.stderr)

bell_raw, bell_json = post_json(f"{a.base}/api/alpha/{a.kind}", body)
print(bell_raw)

if a.park:
    job_id = job_id_from_response(bell_json)
    session_id = resolve_session_id(a.base, a.frm)
    park_raw, _park_json = post_json(f"{a.base}/api/alpha/park",
                                     park_body_for(job_id, session_id))
    print(park_raw)
