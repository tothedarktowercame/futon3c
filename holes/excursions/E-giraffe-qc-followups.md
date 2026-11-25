# E-giraffe-qc-followups — status questions for Joe, from the mission-status census

**Status:** OPEN — IDENTIFY (2026-11-25, claude-5 for Joe; Joe's queue, worked later)

Parent: `futon3c/holes/missions/M-cascade-live-causal.md`. Source: the read-only census of
2026-11-25, `~/storage/cascade-live/mission-status-census.{md,json}`. The census runs futon2
`mission-registry` (`task-document-entry`) over every M-/E-/T- document and compares the result
with Giraffe run 20261125T024914 and with each document's own verdict lines.

Joe, 2026-11-25: the edge cases "would need some examples so I can decide them based on some
substantive material ... if Claude 5 can't decide what to do there, then I think that needs to be
marked as a giraffe follow-up question". Nothing in the census, or in the status proposal
(part B), waits on these questions.

## Decided here (claude-5), with the reason; overrule any of them

- **A closed Status outranks a Gate line.** `futon0/holes/missions/M-capability-star-map.md`
  says "CLOSED — CLOSED 2026-06-10 — operator close via WM pilot cycle #1". The classifier still
  marks it `:operator-gated`, because a prose line beginning "gates** — INV-G is not bolted on"
  matches the Gate pattern, and Giraffe files it `:cancelled`. A gate holds back work that has not
  been done yet, and a closed mission has none left.
- **A record of a gate already passed is not a gate.** `futon2/holes/M-evaluate-policies.md`:
  "**Gate record (2026-07-03):** Joe approved the re-homing and the phase transition in-session".
  This is the only one of the 18 gated items gated by a record.
- **Tickets get the mission table's terminal words.** The ticket table knows only DONE for
  completion. Two tickets that say "COMPLETE" read as `:live`
  (`futon3c/holes/tickets/T-wm-excessive-guardrails-19092026.md`,
  `T-fail-invoke-interrupted.md`). ABANDONED was the same gap, and was fixed in futon2 8dd87c520.
- **Giraffe keeps gated-on-Joe as its own state.** Joe ruled on 11-06 that items gated on him are
  their own class. Giraffe's `missions.clj` instead files every mission that is neither live nor
  complete as `:cancelled`. That covers 14 operator-gated missions, and also the 2 open missions
  the registry marks `:open-mission-without-wants` (M-or-training-as-learning-system,
  M-typed-holes-mathlib-handoff), which are unselectable but not cancelled.

## Q1. Does a Gate line about sending, or a list of test gates, hold back the work?

Today any line that begins with the word Gate or Gates and names Joe or the operator removes the
whole mission from selection (TICKET-GATE-1).

- `futon7/holes/M-demonstration-foundry.md:1165` "**Gates:** send gate = joe (permanently); packet
  review before any outward". Status "OPEN — ARGUE (DERIVE complete 2026-07-06; ARGUE in
  progress)". Classifier `:operator-gated`; Giraffe `:cancelled`.
- `futon7/holes/M-futon-forward-model.md` "**Gates:** G2 `:ok` (no sorry regression); G3 no
  fake-finish (no discharge claimed — the operator ...". This is a list of test gates, and the
  word "operator" in it is what gates the mission. Classifier `:operator-gated`; Giraffe
  `:cancelled`.
- `futon6/holes/missions/M-symbol-grounding-scaling-plan.md:283` "### Gate P6 — Pre-send dry run, with Joe's explicit OK". A
  later phase's heading gates the whole mission now.

If such lines do not gate: these 3 missions return to the live census, at their phase (ARGUE,
IDENTIFY/MAP), and the War Machine may select them; the send step still waits on Joe. If they do:
nothing changes for them, but the rule should say so, so that a later reader does not "fix" it.

## Q2. Does a DRAFT count as open work?

The registry treats DRAFT as not live, and Giraffe lists these docs in neither its open items nor
its counts. Four documents carry it:

- `futon7/holes/E-xiaoxiang-pilot-offer.md` "DRAFT (2026-10-01, claude-17 for Joe).** Not for the
  site yet." This is an outreach offer waiting for Joe.
- `futon6/holes/excursions/E-scopes-math-to-code.md` "DRAFT stub (Joe-sized as *excursion, not
  mission*, 2026-06-01). Owner TBD — assign on reswarm". This is work with no owner.
- `mfuton-share/holes/missions/M-lean-parallel-ports.md` "DRAFT (Joe and claude-1; nothing
  started)". (E-operator-as-attached-agent is the fourth.)

If a draft is open work: these 4 enter Giraffe's open list and need a benefit link or a typed
reason (R1 item 3). If not: they stay out. The xiaoxiang offer would then belong with
gated-on-Joe or outreach rather than nowhere, and "Owner TBD" work stays invisible.

## Q3. A provisional VERDICT and the Status line disagree: which stands?

The 2026-10-09 VERDICT lines (179 documents) and the 2026-11-14 status stamps were both bulk
passes. 22 documents now say two different things.

- `futon0/holes/E-post-commit-hooks-for-web.md` Status "IDEA — deliberately not built (Joe:
  \"let's not do it yet\")"; VERDICT ABANDONED. Classifier `:unknown`; Giraffe `:unstarted`. The
  question is whether "not yet" means parked or abandoned.
- `futon3/holes/excursions/E-cross-prototype-geometry.md` Status "ACTIVE — v0 first-pass run on
  futon2 (2026-04-27)"; VERDICT DONE. Classifier `:active`; Giraffe `:unstarted`. This is also
  closure candidate C4 in R1 item 3's ACCEPT.md.
- `futon3c/holes/excursions/E-R14-red-ring-fill.md` Status COMPLETE (11-14 stamp); VERDICT ACTIVE.
  Here the later stamp says done.

If the later of the two dated statements stands, each document needs a one-line edit, and the
census can apply that rule mechanically. If Joe reads each one, the 22 become a list for him.

## Q4. A closure check says "partly done" while Status names an early phase

Nine of the ten 2026-11-08 closure checks say "partly done". In each, Status still names the
phase the mission had reached months earlier.

- `futon2/holes/M-text-sidecar.md:3` "**Closure check 2026-11-08: partly done.** D1 is done (FTS5
  sidecar accepted ...". Status "OPEN — OPEN — IDENTIFY drafted, awaiting Joe's read". Giraffe
  `:started`.
- `futon3c/holes/missions/M-omni-wm-runner.md` Status "OPEN — chartered 2026-07-26; parcel review
  and live cutover remain". Closure check: partly done.
- `futon3c/holes/excursions/E-apm-drainer.md` Status "IDENTIFY. Code path traced ...". Closure
  check: partly done.

There are two answers. Close the delivered part and open the rest as a new item, which gives each
document one true state. Or keep the mission open at its real phase, which needs the Status line
moved on. Either way, the status proposal (part B) adds a check that fails when a closure
paragraph contradicts the Status line; which of the two fixes it asks for is this question.

## Work items held here (Joe, 2026-11-25): to be worked through interactively, not dispatched

Joe, 2026-11-25: "I would rather not dispatch these as packets now ... it's a little bit too
chaotic ... put these into the same giraffe residual cleanup excursion, and we'll work through
that interactively, separately."

Source: claude-5's status proposal (shadow), `~/notes/claude-5/cascade-live/status-census/PROPOSAL.md`
(§1-§6), its checker `status_check.py` with 19 planted tests, and the shadow run
`~/storage/cascade-live/status-check-shadow.{md,json}` (735 work items: open 373, done 292,
retired 25, held 19, draft 13, standing 2, refused 11; 21 would fail outright).

- [ ] **W1. One status table (futon2).** Missions, excursions and tickets read one table keyed on
  the Status line's leading word (open+phase, gated, held, draft, done, retired, standing);
  unknown words are refused, not guessed. Tests: the planted cases in `test_status_check.py`.
  Closes the ticket vocabulary gap (COMPLETE, CANCELLED read as `:live`).
- [ ] **W2. Exclusion reason (futon2 `live-ticket?`).** Record `:ticket-close-condition-unstated`
  instead of copying status-class (the six T-fail tickets are excluded as `:live`); correct the
  docstring on gating.
- [ ] **W3. Giraffe groups (futon3c).** One group per state, plus refused; no non-live,
  non-complete item filed as `:cancelled`; `:excluded` records the typed reason.
- [ ] **W4. The status check as a repo script (futon3c scripts),** moved out of `~/notes` (not
  backed up), run beside the census, its failures published on the live page.
- [ ] **W5. Registry gate rules:** a closed Status outranks a Gate line; a Gate record of an
  approval already given is not a gate (both decided above); the rest waits on Q1.
- [ ] **W6. Same-commit fold:** a closure check or VERDICT updates the Status line in the same
  commit and is marked `(folded into Status <date>)`; unfolded disagreement fails W4's check.
  The 11 VERDICT and 9 closure-check contradictions are the first cases, and their content is Q3/Q4.
- [ ] **W7. Unconfirmed stamps:** the 123 11-14 "set from Giraffe's latest reading" lines read as
  `UNCONFIRMED`; confirming means a dated reading. Plus the 54 open missions with no phase and the
  11 SUPERSEDED lines that name no successor.
- [ ] **W8. Reload futon2 `mission-registry`** into the serving JVM so Giraffe sees 8dd87c520
  (ABANDONED tickets) and later W1/W2.
