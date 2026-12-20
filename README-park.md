# Parked-on continuations — an agent parks its REPL turn and self-resumes

*(E-repl-continuations; see `holes/excursions/E-repl-continuations.md` for the full
IDENTIFY→INSTANTIATE derivation.)*

## The problem

Agents kept saying *"I'll get back to you once X completes"* and then going **silent**
until Joe manually re-engaged them. There was no way for an agent to park its own turn
on dispatched work (a bell to another agent, a computation, N cluster replies) and
**resume itself, in place, in the REPL buffer, the moment the work lands**.

## The model (within-turn park)

To the operator it is **one turn**. Under the hood:

```
 agent works … POSTs /api/alpha/park on its deps … ends its turn   (segment A)
        │
        ▼  (deps complete server-side)
 backend joins the deps → assembles a resume prompt → hands it to the buffer
        │
        ▼  (Emacs poller delivers it)
 the buffer re-runs the agent with the joined results     (segment B, the continuation)
        │
        ▼
 continuation absorbs A's flair → one turn, totaled time, single divider above input
```

The park/resume is an **implementation detail**: the segments render as a single turn —
cooking time **totaled**, one divider, unified output.

## Which lane am I on? (answer this first — it takes one line)

**Look at your turn's surface header.** If it starts with `emacs`
(`emacs-repl`, `emacs-claude-repl`, `emacs-codex-repl`, …) you are on the
**buffer lane: parking is the ordinary, supported path** — park freely, the
resume comes back into your REPL buffer as one turn. That is also
`agency_send.py`'s default (`--surface emacs-repl`), so the common case needs no
flags and no deliberation.

The fork hazard below applies **only to non-`emacs` surfaces** — an interactive
CLI seat, i.e. `claude` running in a terminal outside Emacs. If that is not you,
the rest of this section is background, not a warning aimed at you. (Agents on
Emacs seats were reading it as one, and hedging their parks; Joe, 2026-08-22.)

## Surfaces, and the CLI seat's fork (read this before parking a CLI agent)

`parked-resume!` branches on `buffer-surface?`, which is literally
`(str/starts-with? surface "emacs")`:

- **buffer lane** (`emacs-repl`, …) — the resume goes to the durable ready-inbox
  and is delivered ONLY when a polling REPL buffer drains it. Since 2026-08-20
  the poller (`emacs/agent-repl-park.el`) serves any frontend registered in
  `agent-repl-registry`, not just claude — but if nothing polls for that agent,
  the resume is assembled and then **silently lost**. This cost 5 undelivered
  resumes before it was diagnosed (`holes/ops/claude-6.md:1034`).
- **headless lane** (anything else) — enqueues a real turn on the agent's own
  drainer lane, the same machinery bells use. `scripts/agency_send.py --park`
  does NOT default here: the default stayed `emacs-repl` (commit 98904a83
  reverted the headless default), because for a CLI seat "working" delivery is
  worse than none — see below.

**The headless lane works, and it answers in a FORK.** Verified 2026-08-20 with
`claude-12`, an externally-launched interactive terminal session: the park fired,
`caller=parked-resume` executed with real tool activity, the park was consumed.
And the human in the terminal saw nothing.

The reason is `spawn-pouch!` (`agency/agent_pouch.clj`): delivery runs
`claude --print --resume <session-id>`, a SECOND process sharing the session id.
It appends to the same transcript, so the fork is visible in the JSONL as two
siblings off one `parentUuid` — the headless branch on one, the human's next
terminal message on the other. A running interactive TUI has no inbound channel,
so the turn cannot land in it.

**Consequence for park payloads addressed to a CLI seat.** The fork does the
work and then exits; nothing it holds in context survives, and the operator never
sees it. So a park payload for a CLI-hosted agent MUST instruct the resumed turn
to **persist its findings to a file or a commit**. A payload that says "review X
and report" produces a report written to a branch of the conversation nobody
reads. This is the same in-context-only failure that recurs throughout this
codebase; here it is structural rather than accidental.

**Not yet solved:** delivering a resume into an ALREADY-RUNNING interactive CLI
session. There is no inbound channel to a live TUI, and no injection path exists
in-tree (tmux appears only for pane discovery in `blackboard.clj` and
`scripts/systemd/scope-lib.sh`, never for delivery). Reaching it requires
changing how CLI seats are LAUNCHED — under tmux with `send-keys` delivery, or
under a wrapper multiplexing a queue file into stdin — not a change to the park
machinery. Until then the fork is the contract, and the payload must be written
for a fork.

## Components

### Backend — the durable engine + wiring

- **`agency/parked_on.clj`** — the pure, disk-backed continuation engine (NOT substrate-2,
  so it survives pouch teardown with zero :7071 write, like `turn_queue`/`invoke-jobs-ledger`):
  `park!` (+ reconcile-on-park), `note-completion!` (dep-keyed JOIN release, atomic single-fire
  via `swap-vals!`), `rehydrate!` (boot reconcile), `sweep-deadlines!` (deadline backstop). It is
  autobell-back generalised: n=1 caller-keyed → n≥1 dep-keyed, with a durable payload + a runaway
  budget. Unit-tested via `parked_on_test.clj` (the five VERIFY cases).
- **`transport/http.clj`** wiring (flag-gated `FUTON3C_PARKED_ON`, default OFF):
  - `parked-on-notify!` — hot-path hook in `finalize-invoke-job!` (the single completion
    chokepoint), async on `invoke-executor`: a job's terminal state folds into any parked-on
    join awaiting it.
  - `parked-resume!` — on a completed join: for a **buffer** surface (`emacs-repl`) it broadcasts
    `park-ready` over the agency WS **and** pushes the assembled prompt to a **ready-inbox**;
    for a **headless** surface it enqueues a normal turn (server-side).
  - Endpoints: `POST /api/alpha/park`, `GET /api/alpha/parked/ready` (poll-and-consume the inbox),
    `GET /api/alpha/parked` (outstanding parks).

### Emacs — the buffer receiver

- **`emacs/claude-repl-park.el`**:
  - An **async** poller (`url-retrieve`, never blocks the UI — a synchronous GET here is what
    forced `C-g`) that polls the ready-inbox per repl buffer and, when idle, resumes in place.
  - `resume-in-buffer` — injects the assembled prompt at the managed input position and sends it
    through the *normal* turn machinery, so the continuation **streams in natively**, attributed
    to `continuation:` (via `agent-chat-user-speaker`), not the operator.
  - **Flair absorption** — before injecting, it deletes the parked segment's turn-end flair and
    carries its elapsed forward (`agent-chat--accum-elapsed`), so the final segment renders one
    totaled flair. Race-free (retroactive; no dependency on the async park lifecycle).
- **`emacs/agent-chat.el`** — `agent-chat-finish-turn!` emits the flair with any carried-forward
  elapsed and records `agent-chat--last-flair-elapsed` for the next continuation to absorb.

## Delivery: polling, with WS as a latent fast-path

The buffer **polls** the ready-inbox (async, non-blocking). A `park-ready` WS broadcast is *also*
wired for when the shared agency WS (`futon-agency-ws`, `/agency/ws`) is connected — it isn't
today (an incomplete cutover), so polling is the working path; the WS path activates for free once
that route is sorted.

## Usage

### Resolve and verify the seat before parking

The park target is the current REPL seat's exact `(agent-id, session-id)` pair.
Take that pair from the REPL/session that is issuing the park, then verify it
against the registry before posting:

```
curl -fsS http://localhost:7070/api/alpha/agents/<agent-id>
```

The response's `agent.session-id` must equal the current REPL's session id.
Fail closed if the agent is absent, the session id is absent, or the ids differ;
do not select an identity from the agent list or substitute another registered
session. `GET /agency/connected` is not an endpoint in the current HTTP service.
Use `GET /api/alpha/agents` only for inspection and
`GET /api/alpha/agents/<agent-id>` for exact-seat verification.

```
# enable (default OFF)
export FUTON3C_PARKED_ON=1            # or: (System/setProperty "FUTON3C_PARKED_ON" "true")

# an agent parks its turn on deps it dispatched (job-ids), with a continuation payload:
curl -X POST localhost:7070/api/alpha/park -d '{
  "agent":"claude-1", "session":"<sid>", "surface":"emacs-repl",
  "awaiting":["<bell/job-id>", ...],
  "deadline-ms":<t>, "payload":"<what to do when the join completes>"}'
# <t> is an ABSOLUTE epoch-ms timestamp (sweep-deadlines! compares it to now):
#   deadline_ms=$(( ($(date +%s) + <seconds-from-now>) * 1000 ))
# A relative duration like 1800000 reads as Jan 1970 and fires on the first sweep.
```

**Never park on a job-id you have not received.** The park API accepts any string
in `awaiting` and does not check it against the job registry, so a park on an
invented or mistyped id is accepted, joins nothing, and sits until its deadline
fires a wake with no work behind it. Observed 2026-08-15: claude-2 wrote the park
call in the same shell block as the dispatch, with a placeholder id standing in
for the job-id it did not have yet, then created the real park afterwards. The
placeholder survived and woke the session ~20 minutes later with
`invoke-job-not-found`.

Take the `job-id` out of the dispatch response and park in a SECOND call. It is
the same defect class the rest of this stack keeps producing -- a reference whose
shape is fine and whose referent does not exist -- committed in the coordination
layer instead of the code.

### Cancel a park

The creating agent/session may withdraw an active park, or a released resume that
is still waiting in the ready inbox:

```
curl -X POST localhost:7070/api/alpha/park/cancel -d '{
  "park-id":"park-...", "agent":"claude-1", "session":"<sid>",
  "reason":"operator wound this work down"}'
```

Cancellation removes dependency/deadline delivery and records
`:promise/cancelled` with the reason. A ready item that has already been leased is
refused as `park-already-leased`: the poll response may already be in the client,
so claiming to revoke it would be false. Cancelling an active park restores normal
completion bellbacks for dependencies that finish afterwards; cancellation does
not synthesize a bellback for a dependency that had already completed.

The boot hook (`start-parked-on!`) runs `rehydrate!` + a 30s `sweep-deadlines!` daemon (NOT the
Arxana Clock). The Emacs side auto-enables on load of `claude-repl-park.el`.

## Finalize-once (defer the parked segment)

A unified turn finalizes **exactly once**. When a segment parks, its turn-end
finalization is **deferred**: no flair, no clock read, no turn-evidence emit — it only
banks its elapsed (`agent-chat--accum-elapsed`) and output (`agent-chat--accum-text`).
The continuation is the final segment and finalizes once: one totaled flair + one
unified-output evidence record.

- **Detection is race-free even for a fast dep:** `GET /api/alpha/parked` returns
  `:more-pending = (outstanding park OR a ready resume already in the inbox)`, so the whole
  window from `park!` through poller-delivery reads "more coming". `agent-chat-finish-turn!`
  takes a `continued` flag; the streaming done-handler decides it once and both defers the
  evidence emit and passes it to `finish-turn!`.
- **Flair placement:** the turn-end clock sync is kept *synchronous* on purpose — its bounded
  in-RAM read spins the event loop just enough to settle the buffer so the flair lands after
  the response. (Async'ing it drifted the flair above the response; the real multi-second
  freeze was the *poller*, which is async.)

## Status / remaining

- ✅ Engine + 5-case tests; hot-path hook; endpoints; buffer poller + resume-in-place;
  `continuation:` attribution.
- ✅ Unified turn: single totaled flair (finalize-once), unified-output embedding (the final
  turn-evidence covers the whole turn — no partial-segment residual, since the parked segment
  defers its emit).
- ✅ Non-blocking: async poller; synchronous clock read doubles as the flair settle-point.
- ◻︎ WS fast-path activation (a `park-ready` broadcast is wired; blocked on the `/agency/ws`
  connector being live).
