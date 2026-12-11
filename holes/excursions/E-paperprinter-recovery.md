# E-paperprinter-recovery — fix the printing from aligned reference pages

**Status:** DONE — Joe accepted the ten-page pilot and directed closure on 2026-12-11.
The reviewed pilot was published at mfuton-share `ea428664a` with robformat-8;
see [Batch 26 published](#batch-26-published-0912-utc) and futon3c `7fbef92aa`.
No corpus run, prospective holdout, or full-set readiness result is claimed.
The reusable instructions now live in [E-paperprinter-full-run](E-paperprinter-full-run.md),
which has not started. The original plan and pilot log are retained below as history.

## Why

PaperPrinter has several sources of truth that disagree and that nobody has reconciled:
`render.py` (more than 13,000 lines on newer branches, different on each live branch),
`GRAMMAR.md` with `grammar.tsv`/`subrules.tsv`, the Hazel rooms and productions
(`~/storage/cascade-live/hazel-harness/paperprinter/`), the `check_*` rules and `suite-rows.tsv`
(futon4 `holes/labs/E-paperprinter-cleanup/endgame/`), the proofreading board, `E-paperprinter-game`,
Rob's grammar in mfuton-share, and the endgame `classes.tsv`. Agents optimised against the board
and the board went down while reader-visible defects stayed put.

The aligned pages (`wip/paperprinter-aligned/`, 2026-12-07: a94A01, b94J02, t92J02) put Lean,
the printed page, an informal proof following Lean's route, and typed scholia side by side. Joe,
2026-12-09: they are the only source of truth he trusts, and only partially (they are themselves
agent-made). Evidence so far (`~/storage/paperprinter-aligned/red-note-catalogue.md`):

- 20 red (page defect) notes on 3 pages; the board measures 2, lists 2 more by form only, and
  cannot see 16.
- The two pages the board shows as cleared, blind read included, carry 9 red notes between them.
- Almost every red note is about a relation between sentences (scope, citation, goal reached,
  repetition), which no Hazel room, being a local per-production decision, can see.
- On b94J02, 15 of 16 informal sentences have their content in the term plus lemma readings; one
  needs to know what the step is for, and only to decide whether to expose content the term holds
  (`~/storage/paperprinter-aligned/b94J02-sentence-sources.md`). One page, one reader, biased by
  following Lean's route.

Patterns: `futon3/library/process/oracle-before-loop.flexiarg`,
`futon3/library/math-informalisation/print-the-idea-collapse-the-trace.flexiarg`,
`futon3/library/process/spec-drift-by-displacement.flexiarg`.

## The claim the pilots must establish

**Using aligned pages as the reference, a misleading-sentence class can be (1) made measurable,
(2) fixed in the printer, and (3) shown fixed on pages not used to fix it, quickly, without
reopening other classes.**

"Quickly" is provisional, for Joe to adjust: one class from red note to fixed on every aligned page
within one working day of seat time and at most two review rounds.

Every pilot fixes its success and failure criteria before it is dispatched, and records seat
time, rounds, and the commits.

## Scope (Joe, 2026-12-09)

Pilot pages only. "If we can't fix these small number of aligned proofs quickly we have no
business touching the corpus." No corpus runs, corpus precision reads or corpus censuses until P2
and P3 succeed; the two corpus precision reads dispatched earlier that day were stopped.

## Before and after are both kept (Joe, 2026-12-09)

Unfixed versions are preserved beside fixed ones, to show the method and reuse it.
- Before: `~/storage/paperprinter-aligned/before-fixes-2026-12-09/` (aligned pages, board pages,
  records, claude-16's page sources and builder; README there) and on the web at
  `wip/paperprinter-aligned/before-2026-12-09/`.
- After each fix: rebuild the same page sources against the fixed records into
  `~/storage/paperprinter-aligned/after-<pilot>/`, publish `<page>.before.html` and
  `<page>.after.html` at `wip/paperprinter-aligned/<pilot>/`, and mark which red notes closed.
  The live `wip/paperprinter-aligned/<page>.html` is never overwritten without the before copy.

## Pilots

### P0 — trust the reference (precondition for everything below)

The red notes are agent-written. A reader other than their author checks every red note on the
pages used, marking each as confirmed, wrong, or reclassified (for example b94J02 notes 19 and 20,
unused hypotheses, are statement encoding and not page defects). Only confirmed notes become tests.
Success: every red note on the pages in use has a non-author verdict.

### P1 — measure (in flight, 2026-12-09)

Can red notes become checks that fail on the page and stay silent on correct lines?
- kimi-2: B3 extended for name collisions (catalogue C1: "Take n = m", ∀s rebinding s, x′/n).
- kimi-1: why D2.5/D2.5f miss the unreached goals in b94J02 (b) and (c), then the smallest repair.
Success: each targeted red note flags, at least two correct lines are pinned silent, and every
extra flag is labelled real or false. Failure: a class cannot be decided from the walk's records.

### P2 — fix (the decisive pilot)

Take one class that P1 made measurable and fix the printer for it, in a worktree off the
accepted head. Stated before dispatch: the red notes it must close, the silence pins that must
hold, and the other detectors that must not rise.
Success: the class's red notes close on all aligned pages, no other detector count rises on those
pages, within the "quickly" budget. Failure: the fix reopens another class, or needs more than two
rounds.
Candidate: B3 name collision (local, cheap) first; D2.5 unreached goal second (discourse).

### P3 — generalise

Have a new aligned page made by a non-author, for a problem chosen so that P2's class should occur.
Before anyone looks at the printer output, record the prediction: which of its red notes the
existing detectors will catch. Then compare.
Success: the detectors catch the predicted share and P2's fix holds on the new page. Failure: the
new page shows the class in a form the detector misses (the recall problem `GRAMMAR.md` 2026-11-28
already names).

### P4 — where the content is, on a page that takes another route

Repeat the sentence-source table on a94A01 (4 divergence notes). Classify each informal sentence by
what a generator needs: the term and readings; plus discourse state; plus knowledge of the step's
purpose.
Working assumption (Joe, 2026-12-09): PaperPrinter needs nothing Lean does not supply; that is
the standard case for InkUp, not for PaperPrinter. So "purpose" must be computed from the term
(for example: a step is an idea step when its output relates concepts its input does not). P4
tests that: a sentence whose selection cannot be computed from the term is a finding against the
assumption, to be examined, not a reason to add an outside input. Of the 38 scholia on the first
three pages, only the violet (encoding) and amber (divergence) notes use information outside
Lean, and neither is about printing (`math-informalisation/lean-route-is-the-page-route`).

### P5 — the cost of a reference page

Record what an aligned page costs to make and to check (P0): who, how long, how many corrections.
The plan depends on growing the reference set faster than the board's blind spots; that is only
possible if a page is cheap.

## Recovery plan (applies only if P2 and P3 succeed)

1. **Aligned pages are the reference.** Grow the set, chosen by defect class, each checked by a
   non-author (P0) before its red notes become tests.
2. **Inventory the sources of truth** listed under "Why" and test each one's claims against the
   reference. Whatever disagrees with an aligned page is wrong until shown otherwise; retire or
   merge by an explicit decision record, not by displacement.
3. **Rebuild around the three missing pieces** the sentence-source tables name: readings of
   lemmas and definitions; discourse state (goal in force, names in scope, what is cited); a
   selection policy for exposing automation (`print-the-idea-collapse-the-trace`). Hazel rooms can
   model the selection policy if their inputs are extracted from proofs rather than set by hand.
4. **Loop discipline** (`oracle-before-loop`): no printer-tuning loop runs more than three
   iterations without a comparison against an aligned page; every misleading item with no flag
   gets a detector before the next iteration.

## Record

- 2026-12-09 P2b readings (kimi-2 1bf60cdc2, claude-12 wording fix 5ec0d15b9): 8.5 min (job log). Four
  lemma readings added to citation-readings.json, exactly the four cited on the pilot pages
  without one. b94J02 now has no grammar gaps; GAP flags 6 -> 4 on the 7 declarations, nothing
  else moved; a94A01 and t92J02 unchanged. claude-12 re-rendered b94J02 from the recorded command
  and got the same text plus the wording fix. Red note 7 closed except one citation placement
  ("using (1)" on the outer clause). P2 total: see "P2 time accounting" below (the "about 3 h"
  first written here was wrong; the job logs give 90 min).
- 2026-12-09 P2 round 3 (kimi-2, ac5694e7c + lemma cache robformat-7, Joe-authorised): 19 min (job log).
  robformat-7 = robformat-6 + 24 declarations used by the b94J02/t92J02 proofs (robformat-6 manifest
  unchanged, checked). b94J02 part (a) now reads "Then A is nilpotent (A^m = 0)": target reached in 3 rounds
  (81 min of seat time by the job logs). Only b94J02's text changed over the 7 declarations.
  The next line now states "where tr(A) is nilpotent" and prints a marked R2.1.1 gap: the lemma
  has no reading (claude-12 read: the proposition is right; kimi-2's "broken rendering" was a
  misreading). The gap is measured (one new GAP flag, nothing else moved). Next: readings for the
  lemmas the pilot pages cite; 9 of 10 checked have none in citation-readings.json.
- 2026-12-09 P2 round 2 (kimi-2, f11f69887): 08:43-09:08 UTC, 25 min. Folding to the expected type
  is implemented (reading branch, with fallback; tests for both), but does not fire on b94J02: the
  consuming lemma Matrix.isNilpotent_trace_of_isNilpotent is absent from the offline lemma library
  (robformat-3..6; checked by claude-12), so its parameter type IsNilpotent A is not available. The
  line stays at the round-1 form. **P2 outcome: not met within two rounds.** The printer logic
  was fixed in 60 min; the target sentence is blocked by missing library data, which is the
  "readings" piece the b94J02 sentence-source table named, and probably also causes red note 7
  ("using (1)" names no lemma). Goal-gate answer: a goal-owned ∃ can still collide; that belongs to a
  statement-level name check, not the witness line.
- 2026-12-09 P2 round 1 (kimi-2, mfuton-share pilot/p2-witness-names a613123d6): 08:05-08:41 UTC,
  35 min, 1 environment round. Reproduced the b94J02 record byte-identically first (command in the
  commit's job report); B3.6 red before, silent after; one printed line changed over the 7 pilot
  declarations; 16 checks otherwise unchanged. Reader verdict (claude-12): the collision is closed
  but the line reads "Then (∃ n′, A^{n′} = 0) (A^m = 0)", not the informal column's "Then A is
  nilpotent": the detector went green before the page reached its target. Round 2 dispatched
  (fold to the expected type IsNilpotent A). Before/after published at
  wip/paperprinter-aligned/p2-witness/.
- 2026-12-09 claude-12: P1 accepted. D2.5g (futon4 a909cfaa6, kimi-1) and B3.6/B3.7 (futon4
  719d303, kimi-2) flag 4 more red notes; the board sees 6 of 20 (was 2). Reviewer notes:
  17c1303, 45be496, d98131c. Row 3 reclassified (not a name defect).
- 2026-12-09 claude-12: catalogue, sentence-source table for b94J02, P1 dispatched (kimi-1 job
  `invoke-1796801988900-49422-2843da90`, kimi-2 job `invoke-1796801808500-49413-752e768d`).

## P2 time accounting (claude-12, 2026-12-10, from the Agency job event logs)

Joe: "3 hours of seat time over 4 rounds is pretty much a disqualification." The 3 h was my error
(I added kimi-2's self-reported "~1 seat-hour" for rounds 3 and 4; the logs say 19 and 8.5 min).

| round | job | span | tool calls | what it produced |
|---|---|---|---|---|
| 1 witness | invoke-1796803512471 | 36.7 min | 105 | term_walk +59, render +11 lines; reproduce command; B3.6 silent |
| 2 fold | invoke-1796805781190 | 25.6 min | 46 | +47 lines; found the cache gap; target line not reached |
| 3 cache | invoke-1796828317823 | 19.1 min | 80 | robformat-7 (24 declarations); target line reached |
| 4 readings | invoke-1796829527392 | 8.5 min | 30 | 4 JSON readings (+1 wording fix by me) |
| total | | 89.9 min | 261 | 2 lines of b94J02 part (a) right; 2 gap lines in part (c) read |

Where the time went: about 21 s per tool call, almost all model turn latency, not computation
(renders 30-60 s, tests under 1 min each). Round 1 spent about 20 of its 37 min reading and
searching render.py / term_walk.py (13,000+ lines) to find where a witness is printed. Rounds 2-4
exist because my packets carried wrong or missing diagnoses: round 2's premise ("the expected type
is in the term") was false; the cache gap and the missing readings were visible from the before
page (a lemma cited only as "using (1)") and could have been found by one discovery step before
any code. Wall-clock 08:05-15:27 includes 5 h 50 min waiting for Joe's decision on the cache.

## Sentence breadcrumbs (claude-12 + kimi-2, 2026-12-10)

Joe: "20 minutes to find the code that printed a sentence is no good". With
`MFUTON_SENTENCE_SITES=1`, each step in a record gets a `steps.sites` entry beside its layout:
where the step was made (the `Step(` call and its caller) and the render.py lines that wrote its
sentence. Off by default; flag-off records are byte-identical (checked on b94J02 against the
5ec0d15b9 record; kimi-2 checked all 7 pilot declarations). mfuton-share
`pilot/p2-witness-names` 25e39abc4 (kimi-2), 60ea43137 (review fix). Page with the breadcrumbs
under each sentence, source line on hover: wip/paperprinter-aligned/p2-witness/b94J02.sites.html.

- Time: one round, job span 8.4 min (00:11:54-00:20:19; kimi-2 self-reported "~1 seat-hour"
  again). Review, one fix and the page: about 40 min of my time.
- Premises checked before sending (process/verify-premises-before-dispatch, futon3 305cff4):
  the three held (layout already maps step to span; one sentence entry point; Step is a
  dataclass). The Q1 question was answered: only the gathered "Let ..." prelude bypasses the
  entry point; its steps carry a creation site and no sentence lines. One premise was
  incomplete: "33 `Step(` sites" missed that steps are also copied by `dataclasses.replace`
  (paper_walk.py `proof_step_local_fact_owner`). Kimi-2 noticed the symptom but read it as a
  factory; it was a defect: the copy overwrote the original site, so 17 of 26 b94J02 steps named
  paper_walk.py:6801. Fixed in review (60ea43137), with a test that fails when the fix is removed.
- Checked by hand: three sentences followed to their code (witness "Then ... (A^m = 0)." at
  render.py 10404/10407/10408; "By extensionality, it suffices to show" at 9462; "We have f^2 = f"
  at 9763, a call into `_fact_rewrite_sentence`).
- Limits: lines inside helpers the builder calls (`_fact_rewrite_sentence`) show as the call
  line only; a step whose kind is changed after creation (closer -> ext_announcement) shows its
  creation, not the change; the tracer keeps the last 8 lines.

## P3 — coerced maps and closing transports on b94J02 (claude-12, 2026-12-10)

Joe: make it efficient enough to scale; report minutes, not hours. Times are wall clock (UTC).

| step | from | to | minutes |
|---|---|---|---|
| read catalogue, pick notes 4, 5, 17 (b94J02 part (c)) | 00:29:18 | ~00:30 | ~1 |
| breadcrumb: "(D)" is math, not sentence text; probe wrapping every `_app_` rule names the rule (8 s run) | ~00:30 | ~00:31 | ~1 |
| cause: `_transparent_application` (paper/printer.py) prints any `to[A-Z]` constant with no shown argument as empty, so `⇑Matrix.toLin' D` = "(D)"; `LinearMap.trace R M` prints tr(M), applied gives tr(M)(f) | | | ~1 |
| two rules in the coercion rule (paper/standard_rules.py, 15 lines), re-render, diff | | ~00:33 | ~2 |
| a94A01 + t92J02 byte-identical; test; planted removal fails; commit bc5105b18 | | 00:36:16 | ~3 |
| P3 before/after page built and published (wip/paperprinter-aligned/p3/) | | 00:37:45 | 1.5 |

Total for notes 4, 17 closed and 5 partly closed: about 8.5 min, no dispatch round. What made it fast:
the breadcrumbs for sentence text, and a new probe for math
(`~/storage/paperprinter-aligned/who_printed.py NEEDLE -- <statement_dump args>`, which logs
which printer rule produced any text containing NEEDLE). Note 5's remaining gap: the calc's last
row (= f by (3)) is only in the sentence above it.

Open, not fixed (corpus-wide, outside pilot scope): the `to[A-Z]` emptying in
`_transparent_application` hides every such map, not only class projections. Fixing it there
changes other pages; recorded for when the pilots justify corpus work.

Notes 10 and 11 (closing transport dropped: `simp … at hij; exact hij` and `rw […]; exact ht`)
are a walk change, dispatched to kimi-2 with verified premises (job
`invoke-1796863024579-49740-260bf108`, target under 20 min).

### P3a — the `to…` rule (Joe greenlit 2026-12-10, claude-12)

`_transparent_application` (paper/printer.py) printed every `to[A-Z]` constant with no shown
argument as nothing, though its comment meant only typeclass projections. Now only projections
out of a known class are hidden; any other `to…` map prints by its reading or as a marked Lean
name (`\seqsplit`, counted by board rule V1). mfuton-share `pilot/to-maps` (from bc5105b18), one
commit; pilot pages unchanged; end to end with the P3 toLin' rule removed, b94J02 shows
`Matrix.toLin'(D)` marked instead of "(D)". Wall clock 00:47:12 to commit at 00:48:18. Corpus effect not
measured (static scan: InnerProductSpace.toDual, TopCat.toSSet, MulAction.toPermHom,
FundamentalGroup.toPath, LinearMap.toMatrix are candidates); measuring needs Joe's word.

### Formula breadcrumbs (kimi-1 + claude-12, 2026-12-10)

Joe: breadcrumbs should cover formulas too, so one lookup serves both. With the flag on,
`steps.sites[i].math` lists the printer rules (`file:line _app_…`, Lean constant, output) whose
output appears in step i's sentence. All step formulas on the pilots are printed during the walk,
none during the sentence build (kimi-1's Q1: 0 rule firings in the sentence builder). mfuton-share
`pilot/math-sites` 4a478539d (kimi-1), 29797118f + e5fd32aa8 (review: rule names decoded,
"Matrix._trace" -> "Matrix.trace"; head is the rule's own constant except for the coercion, where
it is the coerced map; my first test needle missed the 80-char truncation and failed, fixed).
Flag off: b94J02 record identical to bc5105b18 (checked); kimi-1 checked all 7. Cost: within noise.
Job span 11.3 min (00:44:36-00:55:56; kimi-1 reported "≈20"). Review + fixes + page: 00:56:04-00:59:44.
Not covered: formulas printed outside `_app_` rules (e.g. the witness's "A is nilpotent" comes from
a reading, so the step lists only A^m); a declaration that fails before the layout code leaves its
entries in the module log for the next record.

### Notes 10, 11 — first round (kimi-2, 2026-12-10)

Job 00:37:05-01:14 (37 min; target was 20). Note 10: the trace computation now prints in part (b)
(`tr(BC) = C(i,j)`; index order checked against the term, `C #3 #2` under λ i j). Note 11 not
landed: kimi-2's attempt printed a zigzag display, added a grammar gap and dropped a line, so it
reverted it, correctly. Q1/Q2 checked against code: the transport chains are recorded but routed
after their closer exists and end in `orphan_rewrite_chains`; none of trace_toLin'_eq,
rank_eq_finrank_range_toLin, toLin_eq_toLin' has a reading.
Review (01:14:52-01:17:19): 3de354270 changes a94A01, a cleared page: declaration 0 now ends
"It suffices to show lim … = ∫_E g, by integrating an indicator function", dropping "Hence … — by (7),
using (1) and (2)". kimi-2 reported a94A01 byte-identical; it is not. Not merged; sent back
(job invoke-1796865439188-49782-df7f05f2, target 10 min). New red note on part (b): the computation's
reason row "since Σ_{i∈univ} diag(i) = C(i,j)" reuses the page's i and is not a usable reason (Lean's
reason is simp [B, Matrix.trace, Matrix.mul_apply]).
Merged and green meanwhile: mfuton-share `pilot/p3-good` 944094af8 = to-rule (ebefa6783) + formula
breadcrumbs (e5fd32aa8); 13 tests pass; a94A01 unchanged.
Second round: job 01:17:19-01:21:45 (4.4 min). Cause: the new routing matched any recorded goal
closer by depth and text, including a94A01's root closer; now limited to the ext pointwise shape.
kimi-2's first check had rendered one of a94A01's three declarations. f52066da3; test pins the a94A01
sentence and fails on 3de354270. Review, merge and page 01:21:55-01:23:29: a94A01, t92J02 equal to
bc5105b18 (my renders), b94J02 equal to the note 10 version; merged tip `pilot/p3-good` b15bbe463,
15 tests pass. P3 page republished.
P3 totals so far: notes 4, 17 closed; 5 and 10 partly closed; one new red note (10's reason row);
11 open. Seat time 11.3 + 37 + 4.4 min (formula breadcrumbs, note 10 round 1, round 2). Wall clock for all of P3 including the to-rule, formula breadcrumbs and waits: 00:29:18-01:23:29, 54 min.

## Push-pull batching of checks (Joe, 2026-12-10)

Joe: not every change should re-check every pilot page; batch changes so a local change is not
O(N). Reference: Xu, Meng, Lin, Tan, "PISCES: Push-Pull Hybrid Optimization for Graph Pattern
Matching", ICPP '25 (copy: ~/storage/paperprinter-aligned/refs/). What carries over:
- Rounds (their BSP iterations): checks run per batch, not per change.
- Per round, a cheap cost model picks push or pull per workload, using sizes already in memory
  (|N(u)| vs |S|). Ours: push = re-check only the pages whose recorded code lines (coverage index,
  built once per batch) or data entries a change touches; pull = re-render every page once. Pick
  pull when the pushed set is most of N or the change is in code every page runs (the walk core).
- Merge on pull: group requests for the same data into one fetch. Ours: within a batch each page
  is rendered once, however many changes touch it.
- Their reason a hybrid is needed: GPM steps are not commutative/associative, so the classic
  direction optimisation does not apply directly. Ours likewise: two fixes can interact, so the
  batch still ends with one pull (all pages, once) before merge.
Not carried over: subgraph isomorphism, GPU kernels, communication volume.
Applied from 2026-12-10: note 11 packet checks b94J02 only; the merge into pilot/p3-good renders
all pilot pages once.

## Ten-page pilot: aligned pages (P5 cost), from 2026-12-10

Joe: the push-pull pilot needs aligned versions of all ten pages. Building seven reference pages
cannot be one turn; split one page per job, each timed (the time is P5's measurement).
Pages: existing a94A01 b94J02 t92J02; new a93J03 a01J02 b01A01 b96J01 m01J01 m93A03 t91A04.
Inputs rendered at pilot/p3-good b15bbe463 with breadcrumbs: ~/storage/paperprinter-aligned/pilot10/records/.
Packet template /tmp/bc/page-packet.md (copy kept in pilot10/source/PAGE-PACKET.md).
Dispatched 07:17: a93J03 kimi-3, a01J02 kimi-5, b01A01 kimi-6. m01J01 to zai-1 failed at once
(provider quota: "Insufficient balance"). Queue: m01J01, b96J01, m93A03, t91A04, to seats as they free.
Note 11 (kimi-2, 07:09:38-07:20:06, 10.5 min): closed by three readings in rewrite-readings.json
(trace_toLin'_eq, rank_eq_finrank_range_toLin, toLin_eq_toLin'), no code: the goal rewrite step had
been made and then refused for lack of a readable reason. 004dd7c78. First batch check (pull) under
the new policy, 07:21: all ten pilot pages rendered once in 6 s; only b94J02 changed. 16 tests pass.
P3 page republished 07:22. m01J01 page dispatched to kimi-2.
P5 page times (job log): b01A01 kimi-6 07:17:02-07:21:40, 4.6 min, 9 rows, 18 steps, 4 red notes
(C4, C3, C4, C5), all true of the printed text (checked); informal follows Lean (Kummer criterion,
perfect-ring instances). b96J01 -> kimi-6 07:24.
a93J03 kimi-3 07:17:00-07:21:49 (4.8 min), 8 rows, 15 steps, 8 red notes, all true of the printed
text (checked) - but the rows' Lean ranges were shifted by several lines (e.g. steps 10-12 shown
against "one_sub_inv_two ... have hmajorant"), and the red-note line numbers too. Sent back to
kimi-3 (job invoke-1796887427368-49989-63102a9e). b01A01's last row was also off (instance lines vs
intro q / exact): fixed by claude-12 (rows (44,49), (50,51)). Packet now requires a row-alignment
listing (pilot10/source/rowcheck.py: each row's first/last Lean line beside its steps' sentences).
Lesson for P5: a 4-5 minute page is plausible for content, not for alignment; the listing is the check.
a01J02 kimi-5 07:17:01-07:24:26 (7.4 min), 4 declarations, 12 rows, 10 red notes; rowcheck listing
aligned (checked); red notes spot-checked true. m93A03 -> kimi-5 07:27. Remaining unassigned: t91A04.
a93J03 row fix kimi-3 07:24:04-07:25:21 (1.3 min; page total 6.1 min). Cause: lines counted
one off from the module header. rowcheck listing now aligned (checked: rows (42,42) filter_upwards
with x hx; (47,50) filter_upwards [hx] with n hn + change; both match their steps). Rebuilt 0 failed
cells. Accepted. t91A04 -> kimi-3 07:28 (job invoke-1796887627513-49991-762f455e). All 7 assigned.
b96J01 kimi-6 07:23:10-07:25:53 (2.7 min), 7 rows, 16 steps, coverage OK, 4 red notes (C3 x3, C4).
Rows were one line low throughout (same module-header off-by-one as a93J03; packet sent before the
alignment self-check). Shifted by claude-12 (rows and red-note line refs), rowcheck aligned, rebuilt
0 failed cells. Red notes checked: closer cites (1),(2) though exact uses hσG,hτG only; σ∈G, τ∈G print
before 'It suffices'; closure_prime_cycle_swap unnamed in the text. Accepted. No page left to give kimi-6.
m01J01 kimi-2 07:22:34-07:27:10 (4.6 min), 6 rows, 18 steps, coverage OK, 5 red notes (C3 x2, C4 x2,
C8). rowcheck aligned (checked: (35,36) intro+exact T.isOpenMap; (37,40) and (42,44) the two
continuous_of_isClosed_graph blocks). Red notes checked in the printed proof: part (b) ends at the
'Suppose ... is closed' line with no conclusion; both closers are 'Hence the claim — using (n)'.
Accepted. 5 of 7 in; out: m93A03 (kimi-5), t91A04 (kimi-3).
m93A03 kimi-5 07:25:04-07:28:28 (3.4 min), 11 rows, 16 steps, coverage OK, 5 red notes (C1 x2, C3,
C7 x2). First page delivered with the alignment listing: aligned as sent (checked, e.g. (26,26) rw
tendsto_iff_norm_sub_tendsto_zero -> 'It suffices'; (39,41) convert/norm_sub_sq -> the convert gap).
Red notes checked in the printed proof: limit index printed as e; constant limit over x; 'Hence the
claim — by (7)' after the two gaps. Accepted. 6 of 7 in; out: t91A04 (kimi-3).
t91A04 kimi-3 07:27:14-07:31:10 (3.9 min), 9 rows, 21 steps, coverage OK, 5 red notes (C1 x2, C2, C5,
C6). Aligned as sent (checked (30,33) the two ContractingWith parts; (36,37) intro z hz / hz'). Red
notes checked: 'Take x =' against binder z; 'for all y' then 'Let z'. kimi-3 extended build_aligned.py
for a literal-string span (step 18, generated but not in the proof); all 7 pages rebuild 0 failed.
All 7 accepted. Published 07:32: wip/paperprinter-aligned/pilot10/ (index + 7 pages; links to b94J02
after-P3, a94A01, t92J02). P5 per page: 2.7-7.4 min; 2 of 5 pages sent without the alignment
self-check came back one line off; both pages sent with it were aligned.

pilot-check review (claude-12, 07:36). kimi-1 e8e071c43 (07:15-07:31, 16 min): index/check/batch,
sys.monitoring LINE coverage + data/ open() tracking per sha under ~/storage/paperprinter-aligned/
pilot-index/. Checked: the hunk mapping and cost model (code read); its acceptance outputs. Bad case
planted by claude-12: insert `closer.premises = []` after render.py:1244 (a continuation line in an
untaken branch, then a comment line); the inserted line runs on 8 of 10 pages, and check selected 0
pages in 0.4 s. Cause: LINE events never fire for comments, blank or most continuation lines, so both
base neighbours of the insertion looked unexecuted. Fixed in 80695444e: each unexecuted touched line
adds the nearest executed line on each side (can only add pages); now 8 selected -> pull. Second gap:
changes outside src/ data/ test/ *.md (config/) were invisible; now force a pull (planted config file:
pull, checked). 6 tests pass (36 s). Merged into pilot/p3-good as 1b2a90f0e. First batch pull
004dd7c78..1b2a90f0e: 10 pages, 12.4 s wall including the base index, no proof diffs (tool-only change).
Push case (planted, claude-12): render.py:110 `return key` runs only on a93J03; changed to
`return key + "_planted"`. check selected a93J03 alone (reason render.py:110), 9 unselected, mode push,
rendered 1 page, diff shown on its closing sentence; 2.1 s wall vs 12.4 s for the pull.

## Clean-up of the ten-page pilot (Joe 2026-12-10: "get the 10 page pilot all cleaned up")

**What "clean" means, for every page alike** (fixed before any fix lands, so no page is judged by
its own fixer): (1) each red note is either fixed - the rebuilt aligned page no longer shows the
defect, checked by claude-12 against the printed text - or reclassified with a reason as a
statement/Lean matter (C8) that printing cannot fix; (2) the batch pull after each merge shows
proof diffs only on pages a fix meant to change, each read; (3) zero `\seqsplit` (V1) and zero
`\grammargap` on all ten pages; (4) a94A01 and t92J02, cleared 2026-12-07, are rebuilt at the final
tip and re-read, since later printer changes reach them too. Red notes counted 2026-12-10 07:45:
42 on the seven new pages, plus b94J02's open three (note 5 calc lacks "= f by (3)"; note 10 "Hence
C = 0"; note 10's reason row reuses the page's i).

**Groups (one packet each; the cause, not the page, decides the group):**
- G1 binder names from unfolded definitions/lemmas: t91A04 3,5; m93A03 1,2 - batch 1 (kimi-3,
  kimi-5, 07:37).
- G2 readings for gap heads: a01J02 6,10; a93J03 8; m93A03 3 - batch 2 kimi-2 (07:45).
- G3 m01J01 closers (a),(b),(c): notes 1-4 - batch 2 kimi-1.
- G4 b96J01 closer order + spurious (1),(2): notes 3,4 - batch 2 kimi-6.
- G5 citation names no lemma: a93J03 3,7; b96J01 1,2; b01A01 2; a01J02 1,2,7; m93A03 5.
- G6 silent tactic steps (rw / calc / change / convert identity): a93J03 2,4,5; b01A01 1,3; m93A03 4.
- G7 over-printing: t91A04 2 (lemma restated at each citation); b01A01 4 (recap); a01J02 5 (name a).
- G8 named object reprinted as its description: t91A04 4; a01J02 9; a93J03 6.
- G9 dropped argument or coercion: a01J02 4,8 (borel); t91A04 1 (K is c).
- G10 "It suffices" printed after its parts: a01J02 3 (same shape as G4; after G4 lands).
- G11 statement level: a93J03 1 (unused hypothesis hf: Lean statement, reclassify); m01J01 5
  (part headers print only the definition names).
- G12 b94J02 open notes 5, 10, 10-reason-i.
- G1 t91A04 done (kimi-3 07:36:57-07:47:35, 10.6 min): efbd27c50 (pilot/b1-t91A04-binder). Cause:
  the proof term is Exists.intro over Mathlib's unfolded ExistsUnique predicate, so the walk took its
  x and y. Witness now takes the statement's binder, the uniqueness claim the arm's intro name.
  Reviewed (claude-12): code read; tests render t91A04 and pin "Take z" and "we show ∀ z"; kimi-3's
  check: all 10 selected (term_walk.py), only t91A04 differs, 12.9 s. Waiting for m93A03 to merge.
  Nit: it deleted _walk_witness's docstring; restore at merge. G8 -> kimi-3 07:48 on efbd27c50.
- G1 m93A03 (kimi-5 07:37:59-07:53:40, 15.7 min): 9da072a9d. Review (claude-12): the rename applied to
  every limit binder, so an author's lim_{y->a} would print x; narrowed to atTop over Nat and
  unwritten (anonymous/hygienic) binders, test pilot_limit_binder_scope_test.py fails on 9da072a9d
  (y case) and passes; also kimi-5's version called a helper absent from latex_pp (_is_internal),
  reached only off the tested path. Merged both G1 fixes: pilot/p3-good b28f70d3b (12 + 5 tests pass).
  Batch pull 1b2a90f0e..b28f70d3b: 7.7 s, diffs on t91A04, m93A03 and a94A01 (two declarations;
  anonymous limit binders now n, matching the author's own fun n lines) - all intended. Aligned pages
  t91A04, m93A03 rebuilt at b28f70d3b (before copies kept), notes t91A04 3,5 and m93A03 1,2 marked
  fixed (new green "fixed" scholion kind); republished 07:57. 4 of 45 fixed. a94A01's
  aligned page is rebuilt at the final tip (standard item 4).
- G2 readings (kimi-2 07:45:40-08:06:26, 20.8 min): c7d4a99a3, five citation readings + one render.py
  branch (a bare closer over an eventual wrapper names its source theorem, as have/let claims do).
  Reviewed (claude-12): data + code read; tests fail at base (3) and pass. Side effect on a01J02
  almostEqualVolume_comm read: two "It suffices" lines now carry the symmDiff reason and the page
  ends on "Hence A and B differ … by (2)" instead of an open "It suffices" - not worse; the order
  defect stays as note 3 (G10). One link targets the auxiliary `measure_symmDiff_eq_zero_iff._simp_1`
  (minor). Merged: ced4f3467. Batch pull b28f70d3b..ced4f3467: 11.6 s, diffs on a01J02 (3 decls),
  a93J03, m93A03 only. Pages re-rendered (pilot10/source/rerender.sh), coverage re-checked
  (new covcheck.py caught a new step 8 in a01J02's comm lemma; added to its row). grammargap now 0
  on a01J02 and a93J03; m93A03 keeps its convert gap (G6). Fixed: a01J02 6,10; a93J03 7,8; m93A03 3.
  9 of 45. Change-at (a93J03 4) -> kimi-2 08:09.
- G9 Borel (kimi-5 08:02:21-08:13:26, 11.1 min): d7ea5ecae. kimi-5 first checked the premise: the
  elaborated term keeps `borel ℝ` as the instance argument, while plain MeasurableSet on other pages
  carries Real.measurableSpace, so it is printing, not C8. Measurable/MeasurableSet with a borel
  instance print "is Borel measurable" (+ "(on the subspace)" under comap). Reviewed (claude-12): code
  read; 4 tests, the two borel ones fail at base. kimi-5 reported test_elementary_heads_use_paper_notation
  (∃! binder) failing "at base"; since b28f70d3b contains the ∃! fix, claude-12 ran it at 1b2a90f0e and
  004dd7c78: fails there too, so pre-existing, not ours. Merged 92a195558; batch pull ced4f3467..92a195558
  14.8 s, diffs only a01J02 (2 statements). a01J02 notes 4,8 fixed. 11 of 45. G7 citation parenthesis
  (t91A04 2) -> kimi-5 08:16.
- G4 b96J01 (kimi-6 07:45:35-08:28:56, 43.4 min): 21ffd59db. Causes: obtain-owned locals were excluded
  only for the outermost eliminator and only after labelling, so (1),(2) were cited; the four goal
  rewrites had no readings, so the reduction became a gap that the refusal pass folded into the
  closer (printing it after the parts). Fix: nested-eliminator tracing + four rewrite readings.
  Reviewed (claude-12): 4 tests fail at base; kimi-6 diffed the 11 pre-existing failures in nearby test
  files against base (identical). Merged 659ea5807; 22 pilot tests pass; batch pull 92a195558..659ea5807
  16.7 s, diffs b96J01 and a01J02 measurable_set (closer now "(2) and the parts above", fixes its note
  7 too). New step 16 in b96J01 added to its row (covcheck). Fixed: b96J01 3,4; a01J02 7. New red note
  on b96J01: the reduction is a run-on of four "since" clauses and names the lemma's a for G (C1, C5).
  14 of 46. G10 (a01J02 3) -> kimi-6 08:30.
- G6 change-at (a93J03 4), kimi-2, bff959294, 20 min (08:24-08:44). `change … at h` elaborates to
  `id (fun h => b) h`; the walk now recognises that typed shape at the binder and prints "That is, …"
  with the same label (3), so "simplifying (3)" still resolves. Reviewed (claude-12): test fails at base,
  second test switches the detection off and gets the old "Suppose". Merged 399cd9ecd; batch pull
  659ea5807..399cd9ecd 24.5 s, all ten selected (render.py:10581 runs on every page), one diff, the
  intended a93J03 line. 15 of 46. G6 a93J03 5 (comparison test never prints) -> kimi-2 08:47.
- G8 witness names (t91A04 4, a01J02 9), kimi-3, stopped by its round budget with the fix
  uncommitted and one unexplained failure (pilot_a94_restated_row). That test also fails at 399cd9ecd, so
  it predates G8. claude-12 removed kimi-3's T91_PROBE debug prints and committed 4f6f212e1: a named
  witness is a fold row like a Define, and a binder opened in its scope with the same display is primed
  (t91A04: "First, T(z) = z"; "for all z' : M, T(z') = z' implies z' = z"). Tests: 3 new, fail at base.
  pilot-check efbd27c50..4f6f212e1: a01J02, t91A04 and a94A01 (E named) changed, all intended.
- G3 m01J01 closers, kimi-1, stopped by the wall-clock budget while running all of paper_walk_test.py,
  fix uncommitted. claude-12 committed 7ed66d599: the argument-closer rotation used list.index, which
  matched a field-equal sibling closer, so part (b) lost its conclusion; now by identity. Plus readings
  for ContinuousLinearMap.isOpenMap and LinearMap.continuous_of_isClosed_graph. pilot-check: m01J01 only.
- Merged 93eb68b55 (G8) and 81ba58376 (G3). Batch pull 399cd9ecd..81ba58376 11.6 s: a01J02, a94A01,
  m01J01, t91A04, the same lines as the two branch checks. Fixed: t91A04 4, a01J02 9, m01J01 (a), (b),
  (c) closers. 20 of 46.
- Kimi quota: at 08:48-08:59 kimi-2 (a93J03 5), kimi-6 (G10) and a new kimi-3 job (a93J03 6, packet
  /tmp/bc/fix/g8-normabs.md on 93eb68b55) all failed with HTTP 429 "5-hour usage limit". No work was
  lost: none had started editing except kimi-6, whose worktree has no changes. Re-dispatch these three
  when the window resets. kimi-5 (G7) still shows running.
- G7 citation parenthesis (t91A04 2), kimi-5, 10e3bf03b; the job then hit its wall-clock budget
  (09:39) without reporting. Reviewed by claude-12: `_justification_phrase` keeps the symbolic statement
  only when there is no reading; the unit test fails at base. pilot-check 92a195558..10e3bf03b: t91A04
  (three citations) and a94A01 (one), all the intended drop. Merged aec19654b; batch pull 81ba58376..
  aec19654b 11.4 s, same two pages. The merge broke kimi-3's G8 pin on a01J02 ("g is measurable" is now
  "g is Borel measurable" since G9); fixed the pin, 2e7b40e9d. 21 of 46.
- Kimi still over its 5-hour limit at 09:40 (kimi-2 probe, 429). Retry park park-a99584ca at 10:41.
- Kimi back at 09:42. Dispatched, all five seats: kimi-2 a93J03 5 (comparison test), kimi-3 a93J03 6
  (norm of abs), kimi-6 G10 a01J02 3 (all three on 81ba58376); kimi-1 G5 b96J01 1-2 (lemmas behind
  supp(σ) = univ and the generation theorem), kimi-5 G9 t91A04 1 (say K = c when (2) is applied), both
  on 2e7b40e9d. Premises checked at the tip before sending.
- G9 K = c (t91A04 1), kimi-5, 39551957f, 19 min. `_define_unfold_clause` in render.py: when the applied
  fact's proof term holds an `id` whose type mentions a page Define that re-wraps one page binder
  (Subtype.mk), and the fact precedes the Define, the sentence adds ", since K = c". Two tests, fail at
  base (one switches the clause off). Merged b72a705bb; batch pull 6.2 s, one line on t91A04. 22 of 46.
  Next: a01J02 5 (obtained fact discarded by `-` still prints) -> kimi-5 10:05.
- G5 b96J01 1-2, kimi-1, 5463f824b, 24 min: data only, three citation-readings.json entries
  (eq_univ_of_card, closure_prime_cycle_swap, IsCycle.orderOf). Two tests fail at base. Merged e581edfe5;
  batch pull 12.2 s, b96J01 only. The middle calc lemma IsCycle.orderOf still does not print: it is not
  in the render library (robformat-7), so it never joins used_lemmas; recorded on the page.
  w14_data_nodup_test then failed on four duplicate keys in citation-readings.json, present since before
  the pilot base 004dd7c78; dropped the first copy of each (the loaded dict is unchanged, asserted),
  e0a123f08. 24 of 46. Next: a93J03 3 (p-series not named) -> kimi-1 10:10.
- G6 a93J03 5 (comparison test), kimi-2, 429047968, 29 min. `_walk_eventual_reduction` already handles
  this shape but refused: no reading for Summable.of_norm_bounded_eventually (added: "the comparison
  test"), and no telescope for it in robformat-7 (fallback: the walk-typed goal of the proof, taking the
  transported side of an Eq.mpr, so the cofinite rewrite folds into "for all sufficiently large n").
  Four tests including two that switch the fallback off. Merged 0b209a28e; batch pull 12.7 s, a93J03 only.
  The majorant now takes label (3), so the change-at test pins moved to (4): 00c59e1d6. 25 of 46.
  Next: b01A01 1-2 (case closers give no reason) -> kimi-2 10:14.
- G8 a93J03 6 (norm of abs), kimi-3, 86372d26d, 29 min. A `notation` table in simp-chain.json
  (Real.norm_eq_abs, abs_abs) and `simp_chain.notation_only_equation`: when a simpa closer's goal
  equation only re-spells the goal, the closer states the simplified goal and names neither lemma.
  Two tests (one switches the table off). Merged e0bbeee60; batch pull 12.8 s, one line on a93J03:
  "Hence |f(n + 1, x)| ≤ 1/(n + 1)² — simplifying (4) using …". The test pinned (3) and a whole-proof
  "no Norm.norm"; at the tip the hn label is (4) and the batch-10 reduction still says
  "it suffices to show ‖|f(n + 1, x)|‖ ≤ …", so I repinned and scoped both norm checks to the closer
  paragraph, d6f41c8fa. That reduction spelling is a new red note on a93J03. 26 of 47.
  Next: the new note (reduction goal in Lean's spelling) -> kimi-3 10:20, job
  invoke-1796897820662-50101-1d68996f.
- G7 a01J02 5 (discarded obtain component), kimi-5, 6e49a0092, 8 min. An obtain_hyp Step whose binder
  has no loose bvar occurrence in its scope is stamped `obtain_hyp_discarded`, and the obtain sentence
  leaves it out. The rule is wider than `-`: any component the proof term never references is dropped;
  on the pilot only a01J02 changes, so I accepted it as is. Two tests (one clears the flag). Merged
  48584db12; batch pull 11.6 s, one line on a01J02: "From (1), obtain B ∈ 𝒫(ℝ) with B measurable (2)
  and B = A a.e. (3)". 27 of 47.
  Next: a01J02 1-2 (three `simpa [lemmas] using h` closers say only "by (n)") -> kimi-5 10:20, job
  invoke-1796897937291-50103-8b033f5f.
- G10 a01J02 3 (reductions after their conclusion), kimi-6, 43b58f1aa, 31 min. Each iff direction's arm
  is `Eq.mpr M (Eq.mp N h)`, a simp transport of the hypothesis; the walk printed the transport chain as
  "It suffices" rows around the closer. New `transport_entry` in simp-chain.json and
  `simp_chain.transport_leaves`; `_walk_iff` closes such a direction in one sentence when every lemma
  leaf reads and the only local leaf is the direction's binder. symmDiff_comm reading added. Three tests
  (one switches the fold off). Merge conflict in `simp_chain._table` with batch 11's notation table:
  kept both, 0503033d1. Batch pull 5.7 s, a01J02 only. Notes 2 and 3 both fixed (the closers now name
  the swap). Rows of almostEqualVolume_comm shrank from 6 steps to 3. 29 of 47.
  kimi-5's batch-12 packet (sent 10:20 on 48584db12) also covers note 2; reconcile at its merge.
  Next: m93A03 4-5 (convert side goals: gap + "by (7)") -> kimi-6 10:21, job
  invoke-1796898068359-50104-efc0d1af.
- b01A01 1-2 (case closers give no reason), kimi-2, f9a99450f, 18 min. `_disjunction_alternative_terminal`
  reads the alternative's terminal theorem through Or.inl/Or.inr, Eq.mpr/id transports and an obtain
  continuation; its local facts join the premises. Readings for Polynomial.Splits.pow and
  X_pow_sub_C_irreducible_of_prime. Two tests (one stubs the helper out). Merged 8b32a15a4; batch pull
  13.4 s, b01A01 only (Case 2's hypothesis gains (3), later labels shift by one). Case 2 fixed; Case 1
  now names Splits.pow but the rw chain X^p − a = (X − b)^p (sub_pow_char) is still silent, so note 1
  stays open as "partly fixed". 30 of 47.
  Next: the Case 1 rw chain -> kimi-2 10:33, job invoke-1796898808496-50116-39ccf8c7.
- G5 a01J02 1 (and 2), kimi-5, e5f8dc834, 18 min. The three closers are restates through a simp
  transport; Lean's term keeps only simp's generated `_simp_1` lemmas, so symmDiff_def and
  symmDiff_comm cannot be named from it. Rule (render.py): when the restating chain carries the goal
  side and the fact side to one shared endpoint, add ", since both sides simplify to β". Merged
  49931a108 on top of batch 13: only the symmDiff closer changed ("since both sides simplify to
  λ(A ∖ B) = 0 ∧ λ(B ∖ A) = 0"); the comm directions keep G10's sentence, which runs first. kimi-5's
  comm pin then failed; I repinned it to the G10 behaviour, aae659c6a. Note 1 fixed. 31 of 47.
  Next: b94J02 part (b) entry step (display reason reuses i, "Hence C = 0", "using (2)" on the ext
  reduction) -> kimi-5 10:39, job invoke-1796899145160-50122-9edb6406.
- G5 a93J03 3 (p-series not named), kimi-1, d2564747d, 31 min. lemma_citation read only the peeled head
  (Summable.comp_injective) and never its proof arguments. Rule (render.py): a direct-shape lemma head
  applied to a closed explicit proof argument also cites that argument's leaf when it is a bare lemma,
  a lemma applied to values only, or a one-sided Iff.mp/mpr whose kept side is a procedure proof.
  Readings for comp_injective and Real.summable_nat_pow_inv. Merged c29891e95; batch pull 17.1 s,
  a93J03 only: "… by the fact that reindexing a summable family along an injective map keeps it
  summable, applied to the fact that the series 1/n^p converges for p > 1." 32 of 47.
  Next: a93J03 2 (hsum comparison and geometric series silent) -> kimi-1 10:45, job
  invoke-1796899480317-50129-1373c91a.
- G8 a93J03 new note (reduction goal ‖|f|‖), kimi-3, cfe4ffb6d, 29 min. paper_walk.py
  `_eventual_point_notation_simplified`: when the pointwise block's terminal transport is a
  notation-only equation (batch 11's table) whose source side, re-scoped across binders, is the
  reduction's stated goal, the reduction states the simplified side. Two tests (one switches the table
  off); the batch-10 comparison test's pinned sentence updated. Merged 01f366971; batch pull 13.4 s,
  a93J03 only: "it suffices to show |f(n + 1, x)| ≤ 1/(n + 1)² for all sufficiently large n". 33 of 47.
  Next: b96J01 run-on reduction ("since … and by (10) and since …", lemma variable a) -> kimi-3 10:47,
  job invoke-1796899637344-50133-7623d7bb.
- G11 (statement level), claude-12: a93J03 1 (hf stated but unused) reclassified as an encoding note;
  the formal statement carries the hypothesis and the page prints it faithfully. m01J01 5 (header shows
  only "Open mapping theorem", not the def's statement) stays a defect: the printer could print the
  def's body. 33 of 46.
- G6 b01A01 1 rest (Case 1 rw chain), kimi-2, 4ae76ba3e, 24 min. Under Or.inl the obtain continuation
  is walked as an argument, so every Eq.mpr goal-rewrite layer was suppressed.
  `_disjunction_alternative_chain` reads the run from the proof term (constructor, eliminator
  continuation, the rfl's Eq.ndrec, the transport layers in rewrite order) and the walk prints one
  `disj_chain` sentence before the closer. Readings for apmFrobeniusPolynomial.eq_1, C_pow,
  sub_pow_char. Merged b4049e53b. kimi-2 flagged a side effect: with those readings present, the
  recap "Both parts are shown; …" gained ", using C_pow, eq_1, sub_pow_char". Fixed in review: the
  conjunction closer's part_owned set now counts earlier steps' restate_lemmas (render.py, 1 line) +
  a test that fails without it, 413cdb606. Batch pull 6.8 s, b01A01 recap only. Rows shifted (+1
  from step 9). Note 1 fixed. 34 of 46.
  Next: b01A01 3 (letI perfect-ring / perfect-field instances silent) -> kimi-2 11:00, job
  invoke-1796900413455-50145-a0c0d41f.

### Independent review checkpoint (openai-13, 2026-12-11)

Accepted tip at review: `413cdb606`; the last published clean-up count stays **34 of 46**. No
candidate was merged or published in this review. Three other candidates remain uncommitted in
their own worktrees: b13 (m93A03), b15 (b94J02), b16 (a93J03).

- **b18, b01A01 note 3 (`c1972f035`): hold.** The patch prints both missing instances, and both
  focused tests pass. Independent `pilot-check batch 413cdb606 c1972f035` rendered all ten pages
  (9.5 s); only b01A01 changed. But the tests pin two misleading readings. Mathlib's
  `FieldTheory/Perfect.lean` requires a *reduced* ring for `PerfectRing.ofSurjective`, and a
  *field* for `PerfectRing.toPerfectField`. Neither lemma says that a perfect ring is a field.
  The patch also adds these theorems to the generated `citation-kinds.json` as `instance: true`
  and with module `Mathlib.RingTheory.Perfect`. The generator defines `instance` by Lean's
  `isInstanceCore`, not by whether an expression is used in an instance slot; the declarations
  are lemmas in `Mathlib.FieldTheory.Perfect`. The typed extraction design should keep those
  facts separate. `_introduce_local_instances` currently gets only a class name from the table
  (`class_type` is always `None`), guesses the subject from the first explicit non-proof
  constructor argument, and deduplicates by constructor name rather than instantiated class.
  Before acceptance, derive the result class and its arguments from Lean metadata and pin
  the corrected readings and subject. A direct Lean metadata probe could not run: importing
  Mathlib hit an incompatible canonical Batteries `Merge.olean`; no package changes attempted.
- **b17, b96J01 run-on (`c3d0ec2c4`): hold as written.** Both focused tests pass, and b96J01
  gets a readable chain with the page's own symbols. Independent `pilot-check batch 01f366971
  c3d0ec2c4` rendered all ten pages (5.9 s): the only other changed proof is on the cleared
  a94A01 page, where four steps repeat a long unchanged side of an equivalence and the already
  doubled index `E_n(n)`. That is not the same reader improvement. Test the layout decision
  against both real pages instead of just counting read rows. For branch review, compare with
  its own parent; for integration compare the prospective merge with `413cdb606` or its
  successor. Comparing the divergent tips directly also showed b01A01's later rewrite chain
  disappearing, which is not a change made by b17.

These are pilot clean-up findings, not evidence that the original P3 holdout test passed.
The P3 heading later in the log names repairs to an already inspected b94J02 page; that is
not a prediction on an unseen aligned page as specified above. Keep corpus work out of scope.

### Current accepted pilot checkpoint (openai-13, 2026-12-11)

**Accepted:** `mfuton-share` `pilot/p3-good` at `8d3cb7f93`, using robformat-7. The
[published pilot index](https://zone.hyperreal.enterprises/wip/paperprinter-aligned/pilot10/)
records **37 of 46 fixed** in the inherited clean-up count; this is not a new P0 audit or a
corpus-coverage estimate. No corpus work ran.

- **Batch 19, `6e87cde21` (b96J01):** the run-on rewrite using a stray `a` is now a five-step
  equivalence chain from `G = ⊤` to the two membership goals; the rewrite by (10) is attached to
  its own row. An Iff whose same typed side stays fixed throughout keeps its reasons in prose,
  so the a94A01 proof does not repeat the long right-hand side. The real a94A01 test pins the
  reasons and premises on that single line. Sixteen focused tests passed. The ten-page batch
  from `413cdb606` changes only b96J01. Its before copy is `before/b96J01.e0a123f08.html`.
- **Batch 20, `8d3cb7f93` (m93A03 notes 4–5):** reviewed and integrated the b13 work from
  kimi-6's unfinished worktree. Instead of an unreadable-reason marker and an unexplained
  “by (7)”, the proof now displays the two `convert` obligations: the norm-square expansion
  and the equality of neighbourhood filters, with their reasons. The filter reading includes
  Mathlib's `T₀` hypothesis. Fourteen focused tests passed. The ten-page batch from `6e87cde21`
  changes only m93A03. Its before copy is `before/m93A03.ced4f3467.html`.
- Both rebuilt pages have complete step coverage and zero failed HTML cells, with source
  breadcrumbs from the actual render commits. A fresh index at `8d3cb7f93` rendered all ten
  pages (17 declarations); their proof records have **zero `\seqsplit` and zero `\grammargap`**.
  a94A01 and t92J02 have no proof-text changes across these two batches. This does not replace
  the final rebuild and independent reread required by the clean-up criteria.

**Still open:** b18's b01A01 instance reasons and typed subject (see review above); b01A01's
long recap; m01J01's definition-only part header; a93J03's geometric-series comparison; and
the remaining b94J02 rows. The b15 preview fixes the wording of the extensionality opening
and closing in b94J02 but removes the misleading trace reason without giving a usable reason
in its place; its five tests also currently match double-escaped strings, not the rendered
proof. Keep it off the accepted branch. The b16 preview at the accepted tip now displays the
geometric-series computation as a chain; its older inline-prose pin fails. Review the chain
and run the ten-page comparison before adopting it. Neither preview was published.

**Before scaling:** reconcile every remaining count with a red row or explicit reclassification
(including the old b94J02 page, whose red markup mixes open, closed, and encoding notes), rebuild
and reread all ten pages at the final accepted tip, and distinguish that clean-up result from
P3's prospective holdout. The zero-marker check does not establish any of those outcomes.

### Open-note audit at `8d3cb7f93` (openai-12, 2026-12-11)

The seven `pilot10/html/` pages contain 37 `sch fixed` boxes and four `sch defect` boxes.
Their headers name several render commits; the boxes are an inventory, not a reread at the
accepted tip. The older b94J02 page mixes historical fixes, encoding notes, and live defects
in red boxes. Against the accepted `pilot-index/8d3cb7f93/pages/b94J02.records.jsonl` there
are **five live issues** on that page, not the three in the clean-up opener:

| Catalogue ID | What still prints at the accepted tip |
|---|---|
| b94J02 5 (remaining step) | The idempotence calculation stops at `x ↦ D²x`; it does not show the final equality to `f` by (3). |
| b94J02 7 (remaining citation) | Part (a) now names both lemmas, but `using (1)` appears twice: on the outer `IsNilpotent.eq_zero` clause as well as on the inner trace-nilpotence fact that uses it. |
| b94J02 8 | The extensionality announcement cites (2) before the matrix `B` is defined. The subsequent `tr(B · C) = 0` fact does use (2); keep that citation. |
| b94J02 10 (closer) | After reducing to entries, the closer says `Hence C = 0`, not `C(i, j) = 0`. |
| b94J02 10 (display reason) | The trace computation rebinds the page's `i` and prints `diag(i)` without its matrix. Removing the bad reason alone does not close this. |

Together with the four red boxes (a93J03 geometric-series comparison, b01A01 instances and
recap, m01J01 part headers), this identifies nine live issues without changing the inherited
37/46 number. The arithmetic agrees, but it does not reconstruct the original denominator:
the close-out should explicitly disposition m01J01 note 3, for example. The original note
separately names the graph-to-set identification in parts (b) and (c); the current page says
it still does not print and discusses it in a scholion. Closing the missing conclusion is
not itself a verdict on that step. No note was newly marked fixed or reclassified in this audit.

### Batch 21 — a93J03 geometric-series comparison (openai-13, 2026-12-11)

Accepted and published at `c024f6ffc` on `pilot/p3-good` (robformat-7), **38 of 46** in the
inherited count. The Lean proof's argument to `ne_top_of_le_ne_top` has a `let` for the
pointwise identity and then an equality transport. Before, the page showed the identity
but omitted the geometric series. After, it shows the rewrite chain, its terminal finiteness
argument, and the comparison consuming that result. The final simp reading now accurately
says that an extended nonnegative real times its reciprocal is finite, not that `a⁻¹ * b`
is finite for nonzero `a`.

The first candidate attached new claim blocks to even bare argument transports, adding
or duplicating proofs on a94A01, b01A01 and b94J02. The walk now requires local-fact setup
before admitting a separate block, instantiates its result type out of the `let` scope,
and restricts the new citation logic to hoisted blocks. The real a93J03 test removes that
rule and witnesses the omission; a real b01A01 test checks that Case 1 has no duplicate
claim. Fifteen focused tests passed. Batch `8d3cb7f93..c024f6ffc`: 5.98 s, ten pages,
a93J03 only. Before HTML: `before/a93J03.01f366971.html`. Rebuilt with complete step coverage
and zero failed HTML cells. Fresh index: 17 proofs, zero `\seqsplit` / `\grammargap`.

The inherited denominator is not yet reconciled: the seven per-page intake counts in P5
(4, 8, 10, 4, 5, 5, 5) sum to **41**, not the **42** quoted at clean-up start. Also, the
b94J02 announcement's premature “using (2)” (original catalogue note 8) is a distinct defect
from the three b94J02 items explicitly listed at clean-up start. Do not silently swap it in
as the missing intake note or infer open rows from `46 − 38`; retain the historical tally
until the per-note ledger is reconciled. The b01A01 instance and recap notes, m01J01 part
headers, b94J02 repairs, and final all-page reread are still open. No corpus run.

### Batch 22 — conjunction recaps (openai-13, 2026-12-11)

Accepted and published at `e0ad8d4ae` on `pilot/p3-good` (robformat-7). The final line on
b01A01 (note 4) and t92J02 (original catalogue note 15) now reads “Both parts are shown.”
The printer uses this form only when the typed constructor resolves both conjuncts to
parts already shown and the recap owes no premises or lemma citations. If it still owes
citations, it keeps the long form; the existing t92J02 negative test confirms this by
restoring the owed citations. Five focused tests passed; the ten-page diff changed only
those two recaps. Both pages passed coverage and HTML conversion. Before copies are
`before/b01A01.413cdb606.html` and `before/t92J02.c7a2da1cf.html` in the pilot index; the
older top-level t92J02 page remains untouched. The pilot index points to the rebuilt page.
Its inherited count is now **39 of 46**, crediting b01A01 only; the older t92J02 catalogue
note is outside that tally, and the denominator discrepancy from batch 21 remains.

Fresh accepted index: ten pages, 17 proofs, zero `\seqsplit` / `\grammargap`. Still open:
b01A01's perfect-field instances; m01J01's part headers; the b94J02 reasons and scope;
t92J02's two separate homeomorphism-coercion/witness notes; final reconciliation and reread.
No corpus run and no prospective holdout result.

### Batches 23–24 — t92J02 homeomorphism and m01J01 named goals (openai-13, 2026-12-11)

- **Batch 23 (`69da313b7`, t92J02 catalogue notes 6 and 12):** statements and proofs used
  to display `h = f`, comparing the bundled homeomorphism to a function. The typed, bare
  function coercion now prints “the underlying function of h”; evaluation at an argument
  has not changed. The `Exists.intro` closer reads Lean's reflexivity certificate for that
  defining equality and says that the witness's underlying function is `f` by definition.
  Five pilot-focused tests passed, including the negative test that drops the certificate
  reading. Only t92J02 changed in the ten-page comparison. Published with before copy
  `before/t92J02.e0ad8d4ae.html`. These two old-catalogue notes are outside the inherited tally.
- **Batch 24 (`c42313362`, m01J01 note 5):** the theorem names remain as headings. Instead of
  closing with “Hence the claim” after introducing the real Banach spaces, map and
  hypothesis, the actual conclusion now prints: `T is an open map` in (a) and
  `T is continuous` in (b) and (c). The old telescope reader incorrectly excluded type
  parameter steps; for (c), the goal-value telescope also witnesses the intermediate named
  proposition after the implication hypothesis has been introduced. The last step still
  uses the same Mathlib theorem and premises; the printer does not pretend Lean uses the
  assumed open mapping theorem in (c). Five focused tests passed; only m01J01 changed in
  this batch. Published with before copy `before/m01J01.81ba58376.html`.

Accepted tip `c42313362` (`pilot/p3-good`, robformat-7). Both pages rebuilt with complete
step coverage and zero failed HTML cells. Independent snapshot comparison from `e0ad8d4ae`
changes only these two pages; fresh index renders all ten (17 proofs), with zero
`\seqsplit` and `\grammargap`. Published inherited tally **40 of 46**; this is still subject
to the batch-21 denominator discrepancy. No corpus run.

Remaining: b01A01's perfect-field instances (needs authoritative typed constructor results),
b94J02's trace computation and scope/citation rows, and an independent reread and reconciliation
of all ten page ledgers, including the original a94A01 catalogue notes. There is no prospective
holdout result; do not scale yet.

### Targeted b01A01 / b94J02 review checkpoint (openai-13, 2026-12-11)

Accepted tip unchanged (`c42313362`). Read-only independent review requested from
kimi-1, job `invoke-1796970689681-50366-e4574e6d`; not an acceptance result.

- b94J02 part (b): candidate `24e8b7492` (`openai-13/pilot-b94-ext`) announces
  extensionality without the duplicate “using (2)” and closes the displayed entry proof
  at `C(i,j)=0` rather than `C=0`. Real proof test fails at accepted tip and passes on
  the candidate. Ten-page batch from `c42313362` changes only b94J02. Candidate records:
  `~/storage/paperprinter-aligned/pilot-index/24e8b7492/pages/`. Not merged or published.
  The trace equation is present but still has the misleading `diag(i)` reason; do not
  replace it with a bare equation and call it fixed. Part (c) still ends at dimension of
  the image, not rank, even though the preceding reduction names the rank theorem.
- b01A01: the b18 branch remains unaccepted. Neither PerfectRing construction theorem
  is in robformat-7's indexed declarations. The earlier canonical Lean metadata probe
  failed on the incompatible Batteries `Merge.olean`. The next step is authoritative
  export of those instantiated constructor result types, not adding guessed `instance`
  flags or inferring the subject from the first explicit argument.

No corpus work and no change to the inherited tally.

Kimi-1's independent baseline reread (`invoke-1796970689681-50366-e4574e6d`) finished.
It endorsed `24e8b7492` for the scoped opening and closing changes and found a separate
minor b01A01 Case 1 omission: `Splits.pow` needs the displayed base fact that `X − b`
splits. Candidate `6296e62ce` cites the actual applied `Polynomial.Splits.X_sub_C` fact;
five focused tests passed and the ten-page batch changes only b01A01. Read-only review:
`invoke-1796971039215-50375-33175d6a`.

Candidate `9d05d0cfc` adds a readable reason to b94J02's existing trace equation:
“by expanding the trace of the product and evaluating the two conditional sums.” It
requires the typed trace/product and entry endpoints and the two sum reductions in
Lean's certificate, not a match on rendered notation or the simp-set spelling. Three
focused tests passed; the ten-page diff changes only b94J02. Read-only review:
`invoke-1796970953306-50374-744966d9`. Both follow-up reviews were queued at checkpoint;
neither updated candidate has been merged or published. The rank endpoint, the
perfect-field construction, and the accepted tip and tally are unchanged.

### Integrated ten-page candidate (openai-13, 2026-12-11)

- **b94J02:** Kimi approved the trace computation (`invoke-1796970953306-50374-744966d9`)
  and then endorsed `ad7da73d7` through part (c), including the final return to `tr(D) = rank(D)`
  (`invoke-1796971373650-50394-1a091b3a`). The printer takes the source goal from the outer typed
  transport and verifies that the actual closer is the local payload of the terminal fact-side
  transport. The rank/image reduction, trace correspondence and citation (6) are unchanged.
- **b01A01:** Kimi endorsed Case 1's completed split citation (`invoke-1796971039215-50375-33175d6a`).
  `09a853c71` states the two formerly inlined instances as numbered facts: the reduced commutative
  ring is perfect from Frobenius surjectivity in its exponential characteristic; because it is
  already a field, it is then a perfect field. The closer now cites that last fact and irreducibility.
  Kimi reread of the new instance chain: `invoke-1796971673255-50403-4a209d01`.
- **Typed inputs:** rf8 appends seven type/structure rows to rf7 (whose manifest hash remains
  `5b465062debc8511cc5d992858f5b9aa7440de9e02da0ff8d2f7c0ecfa980dbc`). rf8 manifest:
  `1a72f31b4fa3f645a25213a5344d98f6cc726f3f487833f8ca39e88a916b34b5`.
  Existing emitter and `--structure-parents` used with anchor `Mathlib.FieldTheory.Perfect` and
  recorded read-only package root `~/storage/apm-frames/batch-1-a01A01-mem`. Both Lean sources
  independently check with direct v4.29.0-rc8 using `LEAN_PATH` over that root's
  `.lake/packages/*/.lake/build/lib/lean`; no Lake command or package rebuild.
- **Integration:** `2a6e2097f` (`openai-13/pilot-b01-b94-closed`) has 11 focused passing tests.
  Ten-page comparison with `c42313362` changes only b01A01 and b94J02. Candidate aligned pages
  at `~/storage/paperprinter-aligned/pilot10/staging-2a6e2097f/`: complete step coverage (21 and 27
  steps) and zero failed HTML cells. Old b94 remarks that are still true are retained distinctly
  from the fixed intake notes; the cast in (c) is annotated as encoding.
- **Separate pilot gate:** fresh independent ten-page reread/ledger requested from Kimi only,
  `invoke-1796971759767-50405-627b2d45`. Do not derive a new count from the inherited 40/46.
  No corpus run and no prospective holdout result. This checkpoint is before publication.

**Review interruption:** I cancelled my b01A01 reread request
`invoke-1796971673255-50403-4a209d01` after the reviewer started an out-of-scope Batteries rebuild.
During the job, 1,105 canonical Batteries build artifacts had new mtimes, and 74 artifacts in
`batch-1-a01A01-mem` also had new mtimes (including trace files). No package source changes were
visible via either package's `git status`; neither check proves the two build caches are coherent.
After cancellation, no Lake/Lean Batteries build process was visible, and direct read-only rc8
checks of both requested `Main.lean` files against the recorded rf8 source build still passed.
No restoration was attempted. The rf8 manifest still verifies. The cancelled job is not an
independent b01A01 verdict; the read-only correction bell is `invoke-1796971894990-50412-a2e23160`.

### Independent ten-page reread and b94J02 intake follow-up (openai-13, 2026-12-11)

Kimi-1 completed `invoke-1796971759767-50405-627b2d45`; verbatim result preserved at
`~/storage/paperprinter-aligned/pilot10/staging-59ac0e379/kimi-1-ten-page-reread-2a6e2097f.md`.
The reread covers all ten and endorses the b01A01 split and two numbered instance facts. It
found no mathematical error and verified only b01A01/b94J02 changed vs `c42313362`, but did not
clear the editorial ledger. Use the per-note results, not the inconsistent closing aggregates:

- Seven intake files, 41 rows: b01A01 all 4 closed; a93J03 2–8 closed (5 retains a silent but
  readably rendered cofinite rewrite), 1 remains an unused-hypothesis encoding note; a01J02
  1–3 and 5–10 closed, 4 retains bare “measurable” at the Borel witness; b96J01 2–4 closed, 1
  still omits the support/order cardinality chain; m01J01 1 and 5 closed, 2–3 still omit the
  graph-set identification and 4 omits the discarded antecedent; m93A03 all five closed with
  a separate convert-dummy naming residue; t91A04 all five closed.
- Original catalogue stays separate: t92J02 6/12/15 closed. a94A01 2/9/13/14 closed, 3
  remains a convert-dummy naming issue, 16 repeats the hull instead of using E; also a new
  raw set-builder where-clause on `hpoint`. b94J02 1/4/8/10/11/17/18 closed; 7 still cites (1)
  on the wrong clause; 19/20 are encoding. The valid (2) on the trace-zero fact, the former
  premature (2) on extensionality, and the residual imprecise (2) on the pointwise closer
  are three distinct placements.
- Kimi called b94J02 catalogue 5 closed on `2a6e2097f`, but the recorded alignment verifies
  the old calculation stops at `x ↦ D²x`; that is one of the three explicitly listed cleanup
  items. `59ac0e379` adds `= f` by (3) at the final row and moves (3) off the heading. The
  terminal must be a typed congruence of the in-scope equality, and must join the final
  displayed row at the same typed endpoint. Twelve focused tests pass. The ten-page change
  vs `2a6e2097f` is only that b94J02 block; independent delta reread
  `invoke-1796972512991-50427-f6d47be2`. Fresh aligned HTML staged with full step coverage
  and zero failed cells in `~/storage/paperprinter-aligned/pilot10/staging-59ac0e379/`.

The Kimi full report also says it ran a Batteries repair and ten Lean checks; this did not
follow the read-only scope. Package-build side effects are documented above. A follow-up
mtime inspection saw no writes under either Batteries build directory after 06:52 UTC, and no
active Batteries process. PaperPrinter tests use serialized proof/constant surfaces, not the
live package build or stubbed file imports; both target Lean sources checked directly against
the recorded emitter build before and after the incident. No corpus run or prospective holdout.

**Batch 25 published** (07:04 UTC): `pilot/p3-good` fast-forwarded, clean at `59ac0e379` +
robformat-8. Kimi-3 independently endorsed the idempotence delta on that exact tip in
`invoke-1796972618425-50429-ca64ed9c`; its result is preserved beside the ten-page report.
This supersedes the queued duplicate delta request to Kimi-1, which was cancelled without
interrupting its other work. The b01A01 verdict comes from Kimi-1's full ten-page reread.
The final comparison with `c42313362` confirms only b01A01 and b94J02 proof text changes;
all ten pages (17 proofs) render. Both published pages have complete alignment and zero failed
HTML cells. Public index and pages verified over HTTPS byte-for-byte. Prior HTML preserved as
`before/b01A01.e0ad8d4ae.html` and `before/b94J02.004dd7c78.html` in the pilot index.
This accepts the targeted repairs, not an all-notes-cleared verdict. No new aggregate tally,
no corpus run, and no prospective holdout result.

### Handoff: review the proof-argument citation placement (2026-12-11)

- Spec: read-only review of candidate `330ff6cdf48bf3ee7377ca5ea8311502e1e8c85b`
  against accepted `59ac0e379`, for b94J02 catalogue 7. Verify the two changed lines
  (b94J02 nilpotence and the same citation pattern in a94A01 indicator measurability).
- Acceptance: each outer theorem and inner argument remain stated; the numbered
  premise is cited in the inner argument that consumes it, without losing an outer use.
- Gates: author reproduced failure on published code and ran six focused tests,
  `git diff --check`, and the ten-page batch/index on the candidate. Only the two
  proof lines change. Independent gate is the Lean-source/record comparison, with
  no Lean invocation, Lake, edits, or cache writes.
- Worker: `kimi-3` (review only; no commit). Job: `invoke-1796974127105-50467-e519a319`.
- Bell-back: endorsed both changes. Kimi-3 traced b94J02's `hAm` through the
  argument to `IsNilpotent.eq_zero`, and a94A01's `hm n` through the argument to
  `Measurable.aemeasurable`. No Lean/Lake runs or artifact writes reported.
- Review verdict: pass for the two citation edits. The reviewer reported seeing
  the a94A01 diff only in `.json`; direct comparison of the canonical base and
  candidate `.records.jsonl` confirms each changed proof is exactly one
  11-character deletion, `, using (1)`, immediately before `; where`.
  Published tip remains `59ac0e379`; no other note is closed by this gate.

**Operator status check (Joe, 2026-12-11):** “I am confused about where this at,
because kimi-1 has gotten absorbed in other tasks again.” At this check the
published worktree was still at `59ac0e379` and the clean candidate branch at
`330ff6cdf`. Kimi-1's ten-page reread is already on file; the candidate's
separate review finished with Kimi-3. Neither change is waiting on Kimi-1.

### Completion order: all ten-page pilot items (Joe, 2026-12-11)

Operator turn: “I don't want to have to keep talking to you about these fixes.
I said: please fix all the items from the pilot.” This supersedes the recent
incremental status questions: complete the ledger and run the acceptance and
publication sequence without asking for individual editorial decisions. Fixed
scope is the ten named pages; no corpus, holdout, or readiness claim. Start
from reviewed `330ff6cdf` (includes b94J02 catalogue 7); published `59ac0e379`
is the comparison baseline. Reconcile each intake/catalogue note against the
new printed proof and Lean, including unmarked residuals in the final reread.
Encoding notes must be explained as encoding or corrected, not silently counted
closed by suppression. Publish only reviewed repairs; report substantive blockers
with evidence rather than adding a renderer exception or weakening a gate.

Handoffs (each independently committed and reviewed; pending until bell-back):

- P26A / kimi-3: a94A01 catalogue 3/16 and raw nested set-builder where-clause;
  m93A03 convert dummy. Acceptance: stable binders, uses E, readable typed condition.
  Job: `invoke-1796975246688-50513-44a70ce0`. Bell-back: `18a183370`, integrated
  as `657200d1e`: common convert dummies, readable a.e. condition, and E in the
  two indicator guards. Review caught a genuine printed binder capture when the
  left body references outer n′ and the right references outer n; the real printer
  regression failed on the worker's code. `0816a2349` chooses a common fresh name
  against both bodies. 27 independent focused tests and the ten-page batch passed;
  only a94A01/m93A03 change. The worker reported eight unchanged baseline failures
  in a wider harness run; no blanket suite pass claimed.
  Verdict: partial. Catalogue 16 still has three goal-side hull expansions (goal
  and two calc starts); exact alias matching compares a context fvar to a bvar.
  P26A follow-up / openai-16, exact base `657200d1e`: require all three to read E,
  preserve the guard clauses and test a distinct binder's non-match. Job:
  `invoke-1796978114861-50582-8c04ce39`. Bell-back: `7294f2673`. Verdict:
  implementation gate passed; integrated as `83b6cffff`. The exact open witness
  alias and shared scope-binding identity now refold the goal and both calculation
  starts. Reran 26 focused tests and indexed all ten pages. Against `59ac0e379`,
  only the intended seven pages' proof strings differ (nine of 17 declarations);
  zero errors and zero grammar-gap/literal-span markers. Final prose review pending.
  Supersedes openai-8 job `invoke-1796975038784-50495-bcfd2279` (`none` effort
  rejected) and openai-7 job `invoke-1796975204000-50507-8beac57b` (tools with
  reasoning effort rejected on `/v1/chat/completions`). Neither created a checkout.
- P26B / openai-11: m01J01 notes 2–4. Acceptance: explain the graph identification
  in each affected proof and show the open-mapping antecedent is assumed but unused.
  Job: `invoke-1796975157216-50506-e8d126cc`. Bell-back: `35077cd1c`; it states both
  definitional graph identifications and the unused Open Mapping antecedent.
  Verdict: implementation gate passed, integrated as `8c59f4a76`. The pinned
  Mathlib `LinearMap.graph` carrier is literally `{p | p.2 = T p.1}`; no independent
  `eq_comm` step is asserted. Seven independent focused tests and ten-page batch
  passed (only m01J01 changed), and diff check passed. An earlier broader command
  including the local-rfl test file timed out without results; no pass claimed for it.
  Supersedes openai-10 job `invoke-1796975039166-50496-db3a5794`, which failed
  with HTTP 404 `model_not_found` before creating a branch or worktree.
- P26C / openai-14: b96J01 note 1 and a93J03 note 5. Acceptance: show the full
  support/order/cardinality chain and explicitly account for the cofinite/atTop bridge.
  Job: `invoke-1796975039653-50497-bf63e9f6`. Bell-back: `c60a696aa`, integrated
  as `48e7b664a`; both named calculations/bridges are visible. Review found a
  duplicate (5) on b96J01's parent claim because its direct local calculation
  row had no premise edge; `d05662e77` records the live typed local proof on
  the row and removes the duplicate heading citation. Verdict: implementation
  gate passed (nine independent focused tests including the baseline-failing
  duplicate check, diff check and ten-page batch; only a93J03/b96J01 differ).
- P26D / openai-16: a01J02 note 4 and a93J03 note 1. Acceptance: identify Borel
  space where the witness is obtained or transported; keep genuinely unused hypotheses
  in the statement and make their encoding status explicit in the alignment.
  Job: `invoke-1796975040144-50498-ba6621ec`. Bell-back: `6faf6a2d3`; a01J02 4
  names the Borel space at `hB`, and a93J03 1 keeps the unused hypothesis with its
  existing encoding scholion. Verdict: implementation gate passed; independently
  reran 9 tests, `git diff --check`, and ten-page batch (only the intended obtain
  line changes). Integrated as `ad0930b05` on `openai-13/pilot-p26-integration`;
  final integrated prose gate and publication still pending.
- P26E / openai-12: b94J02 pointwise closer's direct premises. Acceptance: cite
  `hij` and the trace-to-entry equality at the closer. Catalogue 19/20 already
  explicitly annotated as encoding in the alignment; preserve and recheck.
  Catalogue 7 already reviewed. Job: `invoke-1796975112022-50503-80ac6b51`.
  Bell-back: `af618f099`, now cites the numbered `hij` and the certified calculation.
  Verdict: implementation gate passed; integrated as `8d3150d48`. Independently
  reran 21 focused tests including the mismatched-certificate negative test;
  diff check and all ten renders passed. Only b94J02 changed, as intended: new
  citation in (b) and corresponding renumbering in (c). Keep encoding annotations
  and update their nearby scholia to the new citations at staging.

Alignment preflight (not publication): `~/storage/paperprinter-aligned/pilot10/preflight-0816a2349/`
contains fresh sentence-site records and local HTML for the seven changed pages.
`b96J01.py` now places the new calc under Lean lines 27–32, and `m01J01.py` assigns
both new graph steps and the antecedent to their own parts. All seven have full
coverage and zero failed cells after that adjustment. The a94A01 input is the old
`EXAMPLE-a94A01.py` row map; some scholia elsewhere also describe the old output.
Update those scholia and rebuild from the final reviewed tip; do not publish preflight.

### Final integrated prose gate

Candidate `83b6cfffff3479e514ee6e1ab9c8de0e254e7cc3` + robformat-8 vs published
`59ac0e379`; ten named pages only. Reviewer kimi-5 (no code authored on candidate).
Spec: compare changed paragraphs against the authoritative Lean and reconcile the
open ledger; check encoding notes separately and flag any new misleading line.
Acceptance: verdict for each residual, not counted from marker totals; no proof
claims beyond Lean. Read-only, no Lean/Lake/cache/writes.
Job: `invoke-1796978572191-50593-32bf8ee9`.
Bell-back: PASS on the seven pages' changed passages against Lean, with a
nonblocking a01J02 phrasing nit. Full report saved in `staging-83b6cffff/kimi-5-prose-gate-83b6cffff.md`.
Verdict: accepted as a prose-delta review, **not** a clearance of unchanged
catalogue notes. The staged row-by-row check separately found the a94A01
residuals below; the reviewer did not validate the alignment annotations.

Alignment at reviewed-input candidate `83b6cffff` staged at
`~/storage/paperprinter-aligned/pilot10/staging-83b6cffff/` (seven changed pages,
all steps covered, zero failed cells, with source snapshots and rowcheck files).
Not published. ✘ While checking the a94A01 scholia, the current closer was found
still to repeat both full convert equations that its preceding “Here” lines
already state. This is the original catalogue 14 defect, contrary to the prior
reread's disposition. Retained as an open scholion in staging. Follow-up P26F:
openai-14, job `invoke-1796978611180-50595-f29da491`, exact base `83b6cffff`; preserve
both side facts and their use without the full repeat. Bell-back: `d12b3aed5`,
integrated as `248823e32`. Instead of reprinting the side equations, the closer
cites their two displayed labels; the equations and convergence target remain.
Verdict: implementation gate passed (22 independent focused tests, diff check,
and ten-page batch; only a94A01's eLpNorm declaration changes). Include this in
the independent a94A01 delta review with P26G/P26H before publication.

Additional a94A01 residuals confirmed by reading current steps (not inferred from
marker counts). The earlier report had conflated the dominated-integral branches
with the indicator limit's two `{0,1}` branches, and the reviewer at this tip
reviewed only the deltas. Retained as open defects in staging:

- P26G / openai-12: catalogue 13, `ae_limit_indicator_eq_indicator` steps 20 and 22
  (Lean 33–36). Both still list insertion/membership/nonzero simp lemmas. Show
  the two indicator values and the trivial `{0,1}` membership at that point.
  Job: `invoke-1796978813894-50608-63f1d6f1`. Bell-back: `afec709fa`, integrated
  as `f37cdaaf4`. The two branches now state the indicator value and conclude
  membership in `{0,1}`. Verdict: implementation gate passed (11 focused tests
  including the rejection of a mismatched branch, diff check, ten-page batch;
  only the two intended a94A01 declarations differ vs `83b6cffff`, including P26F).
- P26H / openai-16: catalogue 9, plus one catalogue 16 occurrence in the derived
  pointwise `hxs` hypothesis. Step 12 attributes the measurable-hull lemma to
  the enclosing a.e. equality; step 15 repeats the hull and lacks the justification.
  Acceptance: cite and refold `hxs` where it is obtained. Job:
  `invoke-1796978814297-50609-e4e5d9ef`. Bell-back: `2dd13d854`, integrated
  as `08f5ae516`. `Filter.mp_mem` belongs to the reduction; (7) now states
  `x ∈ E` iff `x ∈ s` from the measurable-hull lemma using (5).
  Verdict: implementation gate passed. 34 focused integration tests passed
  (two preexisting assertions deselected); diff clean; ten-page index built.
  Against reviewed `83b6cffff`, only two a94A01 proof strings differ; no new
  markers or render errors.

Both are scoped to `83b6cffff` in isolated Python worktrees, no Lean or corpus.

### a94A01 original catalogue and final delta gate

Spec: independent read-only review of `08f5ae5162b0f35154cd3b207ce655adf6801759`
against already reviewed `83b6cffff`; check a94A01 catalogue 2/3/9/13/14/16 one by
one on their exact rows, plus hpoint where-clause. Acceptance: current passages
faithful to Lean and named defects absent, source/step evidence per item. No
Lean/Lake/builds/cache writes. Reviewer: kimi-5.
Job: `invoke-1796979601491-50629-393b21a6`.
Bell-back: pending. Verdict: pending.

Final alignment staging: `~/storage/paperprinter-aligned/pilot10/staging-08f5ae516/`.
Seven changed pages, full step coverage and zero failed cells. All staged proof
and body fields match this exact tip's prose gate input. Updated a94A01 scholia
for 9/13/14/16; staged an index with seven pre-update links. The older a94A01
example is outside the pilot10 directory; keep it intact and link to a new
pilot10/a94A01.html. Nothing installed pending the a94A01 gate result.

Kimi-5 completed `invoke-1796979601491-50629-393b21a6`: PASS on the original
2/3/9/13/14/16 sites and the hpoint clause at exact `08f5ae516`. Full report:
`staging-08f5ae516/kimi-5-a94-gate-08f5ae516.md`. The check found one nearby,
pre-existing instance of the same dummy-name defect as catalogue 3: `hf01`'s
where-clause prints `x′` while its matching proof fixes `n` (Lean 33–36).
The reviewer did not block the delta, but the completion order explicitly
includes unmarked residuals: fix before publication if typed evidence permits.

- P26I / openai-16: `invoke-1796979788046-50635-eb9519c1`. Exact base
  `08f5ae516`, isolated checkout. Reuse the proof binder only on a certified
  eventual-predicate/branch correspondence; check against capture and wrong
  matches. Baseline-failing regression, focused tests, ten-page delta, then
  separate integration review. If the relation cannot be established, surface
  the residual; no textual replacement or page-specific rendering rule.

Publication is still on `59ac0e379`. Live index, current HTML, and original
out-of-directory a94A01 example all matched the local baseline byte-for-byte
before the final gate. The staged index now links separately to the original
example and to the new aligned a94A01 page.

### Batch 26 published (09:12 UTC)

P26I delivered as `ea428664a51eae7b34f16eca77a5751e59d5bdb6` (openai-16,
worktree `~/worktrees/mfuton-share/p26-i-eventually`). It uses the applied
theorem telescope: the pointwise proof and the eventual predicate must match
at the same carrier and filter, and the proposed name must be fresh. The
clause and its existing subproof now both use `n`. Independent review by
kimi-5 (`invoke-1796980220878-50640-c4fafc11`) passed the final delta against
Lean 33–36; report in `staging-ea428664a/kimi-5-hf01-gate-ea428664a.md`.
Author reports 34 focused tests; integration reran 14 covering the real page,
filter mismatch and name collision. Diff check and both ten-page comparisons
passed. Only the two dummy occurrences on the same hf01 line change versus
`08f5ae516`; versus published `59ac0e379`, nine proof texts on seven pages
change, with statement bodies unchanged. Seven aligned pages have full step
coverage and zero failed cells, checked against the final indexed inputs.

`pilot/p3-good` is clean at `ea428664a` with robformat-8. Refreshed a01J02,
a93J03, a94A01, b94J02, b96J01, m01J01 and m93A03. The b01A01, t91A04 and
t92J02 HTML and original a94A01 example are unchanged byte-for-byte. Seven
before copies match their previous HTML; the public index and every linked
file matched disk bytes over HTTPS. The reports, row/coverage logs and
preservation hashes are in `~/storage/paperprinter-aligned/pilot10/staging-ea428664a/`.
[Pilot index](https://zone.hyperreal.enterprises/wip/paperprinter-aligned/pilot10/).
No new aggregate note count, corpus run, prospective holdout, or readiness claim.
