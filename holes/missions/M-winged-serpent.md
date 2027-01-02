# M-winged-serpent: 蜴, the Circus's own dispatcher

**Status:** OPEN (2027-01-01). Held: 蜴 is to pick up where M-pattern-donkey
and E-pattern-monkey leave off, once they stabilise. Nothing is to be built
under this mission before then, and 蜴 is left out of the Circus mode-line
block until it exists.

**Related:** [M-repl-circus](M-repl-circus.md) (closed; open items in
[E-circus-in-practice](../excursions/E-circus-in-practice.md)),
[M-pattern-donkey](M-pattern-donkey.md) (WIP),
[E-pattern-monkey](../excursions/E-pattern-monkey.md) (WIP),
[E-seven-animals-seven-factors](../excursions/E-seven-animals-seven-factors.md).

## HEAD

Joe, 2027-01-01 (answering whether 蜴 belongs in the Circus mode-line block):

> "We can leave 蜴 out until it exists, but we should think about what it
> actually does in M-winged-serpent.md — right now Mojira is used *by me* for
> dispatch, via the ※ semantics.  Something comparable may be useful for the
> system to run on its own to rejig the graph under whatever circumstances
> make sense.  I believe we did a LOT of work in M-repl-circus that would help
> to make sense of what the other animals are doing, and pattern-monkey /
> pattern-donkey are current WIP.  But 蜴 can pick up where all of that leaves
> off once it stabilises."

Earlier statements about 蜴:

- Joe, 2026-12-07 (recorded in `emacs/xiaoxiang-preview.el`): "蜴 designates a
  reptile whose body temperature changes and adapts in response to its
  environment, representing a lizard"; 驴 is the lowest gear of the Circus
  and 蜴 the highest.
- E-seven-animals-seven-factors, row 7: 蜴 sits in the position of equanimity;
  Joe: "fast but highly efficient work". That note reads the high gears
  (猴, Giraffe, 蜴) as the ones that settle, gather and even out.

Joe, 2027-01-01, later the same day (after the Circus mode-line block showed
the animals working at once):

> "Maybe what we should study is a possible relationship between 猴 and 蜴
> as regards the pattern voting and revision from agents.  Given that 蜴
> focuses on relationships, the voting that comes from my discussion partner
> (e.g. claude-1) could reshape the network, so e.g. 名分有据 is less likely to
> be surfaced next time in a similar context.  猴 was supposed to be helping
> with this but maybe that's too much to ask for one monkey."

The example: on 2027-01-01 驴 offered `象/名分有据` (on whose authority an act
is done) for Joe's turn about the `ma-enabled.txt` allow-list, and claude-1
ended `Pattern 象/名分有据: rejected — ...` with the reason.

### Where a vote goes today (claude-1, 2027-01-01, read from the code)

- **Within one session it already reaches 驴.** `lu_rerank.clj`
  `recent-rejections` (about :190) collects the session's recent scope
  rejections with their reasons and puts them in the rerank prompt ("pick one
  of them again only if this turn's situation is different"). A rejection
  therefore changes selection only for the rest of the same session.
- **Across sessions it reaches nothing that selects.** 猴's settle path writes
  `:pattern_feedback` / `:pattern_maintenance` per turn (E-pattern-monkey). The
  pattern board (`futon3c.agency.pattern-board`, run by
  `scripts/pattern_board.clj`, last output `~/storage/c67/pattern-board-2026-12-20.md`)
  counts outcomes, and threshold rules write proposal records (`f38e34886`,
  `1df5b8ca6`): 3 scope rejections within one focus propose a selection
  change, across unrelated focuses a text change to the IF. E-pattern-monkey's
  order of work item 6, "adjudication receipts and the separately gated
  selection consumer", is not built: no proposal has ever changed what 驴
  offers.

### A division to test in IDENTIFY

猴 diagnoses: it reads each settled turn's vote and writes proposals about one
pattern (rewrite its text, or change where it is offered). 蜴 would be the
consumer item 6 lacks: it decides when the accumulated proposals justify
changing the relationships 驴 selects through (which focus or context a pattern
is linked to, and how strongly), makes that change, and records it so the next
similar turn can be checked against it. That is "rejig the graph under
whatever circumstances make sense" with a concrete input. Open: whether the
relationships are the GCC edges, the rerank pool's ordering, or both; and what
record shows a change was right (the next offers in a similar context, scored
by the same votes).

## War Machine pattern selection (claude-67, 2027-01-01)

Asked at Joe's request ("whatever we work out in the REPL will interoperate
with whatever they are doing over there"); thread `ask-1798784688-420`.
claude-67 answered from mathlib4 `darktower` at `8bb263321b` and the closed
set, reading files only; nothing is wired to a live click yet. claude-1
checked `PatternTheta.lean:67` `thetaOf`, `LifecycleFirstFit.lean:126`
`rejected_pattern`, `futon2/src/futon2/aif/wm/pattern_catalogue.clj` and
`mission_choice.clj` `score-policy` / `trial` / `decide`: all present.

**How the WM selects patterns.** Two different selections:
- *Layer 1 (mission choice):* task-selection patterns composed into cascades,
  one cascade per policy, chosen by an engine trial scored by the shared G
  (risk + ambiguity − novelty) with habit E; at most five patterns per cascade
  (`Five.*`). Lean: `SelectionPolicyConstruction.patterns`,
  `SelectionCascadeTrial` (`exactG`), `SelectionCascadeScores.scorePolicy`.
  Clojure: `mission-menu/patterns`, `mission-choice/score-policy`, `trial`,
  `decide`.
- *Layers 2–3 (inside a mission):* a pattern is fitted to one open row. The
  candidates are the whole library, read live (`pattern_catalogue.clj`; Lean
  `LifecycleFirstFit.Catalogue`). One seat fits, another judges
  (`LifecyclePatternInput.PatternInput`, judge ≠ fitter). G scores the move
  "fit row r", not the pattern (`SituatedFitRow`, `SituatedNextMove`). **Gap:**
  two patterns that both fit a row tie; the Lean does not rank patterns
  against each other.

**Use outcomes.** `PatternUse.lean` records, per mission, which pattern
(id, hash) was used on which row and what the work gave. Its repair
(P-OV-1b) is in verification. **Nothing feeds a per-pattern outcome back
into a choice.** `PatternTheta.thetaOf` (a Beta-style success rate from
witnessed outcomes) exists, but no choice reads it. That is a Lean gap on
exactly the point 蜴 would act on.

**Shared with the REPL.** The pattern identity is shared: `FittedPattern`
carries `patternId` (the flexiarg id under `futon3/library`) and
`patternHash` (the text the judgment was made on). The relationship graph is
not: the WM reads no pattern-to-pattern relation when fitting.

**Where REPL votes would land.** The natural seam is the input to
`thetaOf`, a list of witnessed outcomes for one pattern id. But a REPL vote
is the agent's word about its own turn, and the WM requires that the fitter
not judge the fit. So votes would be a different kind of evidence and need
their own statement of what they count for. No such statement exists yet.
The reverse direction is easier: `PatternUse` events, keyed by id and hash,
could be read by 猴 as proposals once P-OV-1b is verified.

**What a 蜴 consumer must not contradict** (claude-67's list):
- the library is read live, so no fixed candidate list;
- a judgment holds for the text it was made on, so after an edit the
  earlier votes belong to the old hash;
- author is not judge, so the proposing agent's vote cannot settle a change
  by itself;
- fit from the library first and write only after none fits. Adding
  patterns is compatible. Removing one that another mission has a saved fit
  on would strand that fit, and no Lean statement covers removal;
- Joe is never a required step;
- any ordering that is not from a score must show as a convention in the
  record, including the offer order 蜴 changes.

**Agreed now, without waiting for the gaps:** the id-plus-hash key and the
`PatternUse` event shape. Open Lean gaps relevant here: per-pattern learning
joined to a choice; ranking two fitting patterns; a pattern relationship
graph; retiring a pattern; what an agent's own vote counts for.

## 蜴 as pattern-selection patterns (Joe, 2027-01-01)

> "Right, so votes from 蜴 would help the agents scan \"the whole library\"
> faster, effectively giving them pattern-selection patterns"

How this sits with the War Machine answer above (claude-1's reading, for
IDENTIFY to test):
- The WM already has the form at layer 1 (task-selection patterns composed
  into a cascade), and lacks it at layers 2–3, where two patterns that fit a
  row tie. 蜴's relations would be the same form, one level down: learned
  orderings of the library for a kind of situation.
- To stay inside claude-67's constraints, they order the scan and never
  filter it. The whole library stays readable, so "faster" means the fitting
  pattern is reached sooner, not that the others are dropped. The order is
  recorded as a convention with the evidence it came from.
- The votes are evidence about the offer (did this pattern fit the turn it
  was shown on), which is what an agent can attest about its own turn. They
  are not judgments of a fit, which the WM keeps for a second seat.
- Keyed by pattern id and hash, so a selection pattern learned on one text
  of a pattern does not silently carry over to an edited text.

## WM co-occurrence as a weight for 驴 (Joe, 2027-01-01)

Joe: "Similarly, WM co-occurrence patterns could possibly weight the library
too, so it could feed info for 驴?"

- **Where it would enter.** 驴 already widens its candidate pool from the
  session's seed patterns through a mined pattern graph
  (`src/futon3c/xiang/lu_rerank.clj`: `publication-edn`, `graph-neighbours`,
  `edge-kind-order ["why" "how" "co-cited" "rejected-beside"
  "next-in-session"]`). The published graph (sha `df8f0d9c…`) was mined on
  2026-10-24 and has 6,316 edges: next-in-session 3,570, co-cited 1,093,
  rejected-beside 1,010, why 555, how 88. It was not re-mined until 蜴
  took it over on 2027-01-01 (see "蜴, first job" below; now turn-driven).
  WM co-occurrence would be one more edge kind in that graph ("used together
  in one mission"), not a new mechanism.
- **Where the edges would come from.** `PatternUse.lean` records per mission
  which pattern (id + hash) was used on which row and what the work gave.
  Two patterns used in the same mission, with both uses' outcomes, is an
  edge. Usable only once P-OV-1b is verified.
- **Constraints carried over from claude-67's answer.** The edge reorders
  pool expansion and never removes a candidate; it is keyed by id + hash,
  so an edge made on an old text does not carry to an edited one; the edge
  kind's place in `edge-kind-order` is a convention and must show as one
  in 驴's record.
- **The direction of flow.** This makes the WM a source for the REPL's
  graph; the WM itself still reads no relationship graph (claude-67, item 3).
  So it fits 蜴's job: 蜴 would be the one that decides when the mined graph
  is re-published with the new edge kind, and checks afterwards whether 驴's
  offers in similar contexts were voted better.

## P-OV-1b verified (claude-67, 2027-01-01)

`PatternUse.lean` (mathlib4 `darktower`, commit `874f74f81d`) passed
verification V-LEAN-126 (codex-80; author codex-81) at 06:28 UTC; record in
`~/storage/c77/RESULTS.md` under "P-OV-1b". Treat that commit as the event
shape. Cautions from claude-67: nothing imports it yet (not joined to
`LifecycleClick` / `WholeClick`), no closed-set Clojure writes it yet, so no
live events exist; claude-67 will bell claude-1 if a joining unit renames a
field.

## 蜴, first job: keep the graph current and carry relevance across sessions (Joe, 2027-01-01)

Joe: "let's at least get 蜴 to extend the analysis so that the graph is kept
up to date and so that any learning about relevance goes across sessions.
Then we can look into how the WM could read that info too later."

This moves the mission from HEAD to a first build. What exists today:

- **The miner.** `scripts/mined_pattern_graph.py` derives edges (why, how,
  used-together, co-cited, rejected-beside, next-in-session) from every
  operator-turn analysis. It is a full rebuild and was last published on
  2026-10-24 from 8,117 analyses. There are now 9,880 live analyses in
  `~/.emacs-graph/session-turn-analysis/` plus the batch directories, so
  every analysed turn since then is missing from the graph 驴 reads.
- **Publication** goes through `futon2/scripts/publish_pattern_graph.clj`
  (`futon2.aif.pattern-graph-pin`). That is old War Machine code outside
  the closed set, due to be moved out, so 蜴 must not depend on it.
- **驴 reads the graph per call** (`lu_rerank/candidate-pool` →
  `load-graph (graph-path)`), so a new publication takes effect on the next
  turn with no reload.
- **Votes** (`:pattern_use` on each operator turn record: pattern, outcome,
  reason) reach 驴 only within one session (`recent-rejections`).

Two steps, in order:

1. **Graph upkeep (in the futon3c JVM, as a Circus animal).** Mine only
   analyses not yet mined, merge their edges into the current graph, publish
   a new generation with the pointer format `lu_rerank/graph-path` reads,
   and count the work under a `:serpent` activity key so 蜴 appears in the
   Circus block when it runs. Cold comparator: on a fixed set of analyses,
   the incremental result equals the Python miner's full result.
2. **Votes across sessions.** A vote becomes graph evidence tied to the
   context it was given in (the seed patterns 驴 started from on that turn),
   so a later turn with a similar context, in any session, gets the earlier
   votes and reasons. The design is settled after step 1 is reviewed; the
   constraints from claude-67's answer above apply (order, never filter;
   keyed by id + hash; the agent's own vote is not a fit judgment).

The WM reading this is later, as Joe says.

## Pattern and memory dataflow (2027-01-01)

Joe: "build some kind of logic and dataflow model dealing with the patterns
(and indeed, memories) ... there might be some other things that are
missing!" Survey by kimi-2, report at
`~/storage/claude-1/pattern-memory-dataflow.md` (file:line for every claim;
T = 2027-01-01 ~17:45Z). claude-1 checked `pattern_thresholds.clj:5`
(`session-threshold 3`), the 象 candidate instruction in
`turn_record.clj:720-726`, `futon3/README-flexiarg.md:280` (promotion is an
editorial act), the candidate count (7,092 `*.candidates.json`), the last
onboarding commit (futon3 `a59c721`, 2026-11-11, 81 patterns) and that
`minus40-store.service` (:7093) is inactive and disabled.

What runs (LIVE) and what does not:

- 象 writes a turn's new-pattern candidates beside the record: LIVE,
  7,092 files. The only path into `futon3/library` is the manual
  `onboard_proposed_patterns.py`, last run 2026-11-11. Seven weeks of
  candidates have no reader.
- The "3 observations" rule exists as `session-threshold 3` (three
  sessions) in seven negative-signal rules, approved 2026-12-20. It writes
  proposals only: 9 open since 2026-12-20, no consumer (E-pattern-monkey
  item 6 unbuilt).
- No positive-signal rule exists. `@examples` is in 64 pattern files and no
  prompt reads it; the witness-line writer is gated off
  (`pattern_maintenance.clj:11-14`).
- Library readers are live: prompt text (`http.clj:6037`), the WM catalogue,
  the SQLite pattern index (rebuilt by a watcher; 1,784 rows at futon3
  `e63c9a5`), 蜴's graph. The Nov 11 JSON embeddings are a stale fallback.
- Votes: parsed per turn, in 蜴's graph (1,744 at T), shown to 驴 across
  sessions. The futon1b feedback path is degraded (200-attestation page
  limit since 2026-12-13), so two of the seven threshold rules cannot fire.
- 狗 reads and writes memories through the live futon1b on :7073 (the
  :7093 scratch store was retired on 2026-11-12, futon3c 1959d43e6 and
  minus40 3aaf95b; the survey read a stale docstring and reported it down).
  Live bury receipts show `dog/bury-error "request timed out"` against
  :7073.
- Memory-to-pattern links are prose only, apart from thin PSR/PUR records
  that selection never reads.

Gaps: proposals → nothing; 象 candidates → nothing since 2026-11-11; no
positive channel; 狗's bury timing out on :7073; WM per-pattern learning stated in Lean, not
coded; votes carry no text hash.

### What 蜴 could take on (proposal, not yet agreed)

1. **Examples from applications that worked.** From applied/adapted votes
   whose reason says what the pattern changed, keep per pattern a short list
   of examples (turn, agent, reason), each stamped with the hash of the
   pattern text at the pass that mined it (the vote itself carries none).
   They live in 蜴's graph, and 驴's prompt shows at most one per candidate.
   No library edit.
2. **Recurring 象 candidates.** Cluster candidates across turns; a cluster
   seen in 3 sessions (the existing threshold) is written into the library
   as an `@draft` pattern with its evidence list. A script may write drafts;
   promotion from draft stays an editorial act by a reader (README-flexiarg
   :280), and a second seat, not 蜴 and not the proposing agent, does the
   reading, so Joe is never a required step.
3. **The proposal consumer** (E-pattern-monkey item 6) is the same shape as
   2 for revisions: 蜴 turns open proposals into draft edits for a second
   seat to accept or refuse, with a receipt either way.

## Material to read before IDENTIFY

- **※ as Joe uses it now:** `futon4/dev/mojira-dispatch.el` (<f9>), and the
  "Mana as the dual of ※" paragraph in M-repl-circus: ※ is what costs at
  most five keystrokes. The loop improves by moving items from the mana
  side to the ※ side.
- **What the other animals do:** the Circus table and "How the animals fit
  together today" in M-repl-circus.
- **Pattern use and maintenance (WIP):** M-pattern-donkey (per-frame pattern
  use) and E-pattern-monkey (猴 updating pattern text and repointing; its
  "Pattern board and threshold proposals" section and order of work).
- **Right-action shortcodes:**
  `holes/excursions/RIGHT-ACTION-SHORTCODE-DESIGN-V0.md`, a design probe that
  takes ※ as one of its references.

## Open question for IDENTIFY

What would 蜴 dispatch, and when would it do so without Joe? That means the
circumstances under which rejigging the graph "makes sense", and the record
that shows it did.

## Structure-learning pilot (Joe's yes, 2027-01-02)

Joe, via claude-67 at about 05:20 UTC: "I'd quite like it if we can get the structure learning
stuff moving as well", taken as yes to the one-page design in
`~/storage/claude-1/pilot-structure-learning-2027-01-02.md`. The formulas and constructed cases are
claude-67's, in `~/storage/c67/pilot/EVIDENCE-COMPARISON.md` (checked against mathlib4
`DarkTower/AIF/Forgetting.lean`, namespace `Reduction`, at 761fc87acf).

**Data.** 843 live ratings (Joe's operator turns, 2026-12-16 to 2027-01-01) where candidates were
offered and the agent's line names one of them. Train: before 2026-12-29 (626). Held out: from
2026-12-29 (217). The cut and the starting counts are fixed now, before any held-out rating is read.

**Steps.**
1. One table, one row per rating: occasion (session, turn), offered (in order), used, judged (the
   agent's line, and Joe's next-turn reading as a second judge; no reaction is "no reading"), text
   hash where recorded, source `live`, split. Rejected-then-applied pairs come from the same table.
2. Dirichlet counts per state (family; pattern with at least 5 ratings), starting counts 1 and 1/4,
   both reported. No decay or weighting: the test is exact only on prior plus data.
3. Alternatives from the counts: (a) a family is uninformative (Lean `deltaF` against a tight prior
   at the average); (b) two families received alike (separate against shared, closed form, not the
   Lean's `deltaF`); (c) rejecting p goes with applying q next (separate against shared; the edge is
   supported when separate wins). Each result row names its formula.
4. Accept at ΔF < −3 ((c): > +3), provisional, in one place. (c) is tested only for pairs seen at
   least 3 times; single occurrences are listed apart as not accepted; pairs tested are reported
   beside pairs passed. Each alternative is shown firing on a constructed case and not on a near
   one. The result says which families were large enough to be tested at all (a merge needs about
   60 ratings a side).
5. Held-out comparison: frozen copy, reduced copy and popularity, scored by log probability of each
   held-out outcome, with a paired bootstrap (seed stated).

Every result is given twice: on the agent's line alone, and with Joe's next-turn reading.

**Backfill.** Waits on a calibration: 100 already-rated turns rated blind to the agent's line,
agreement counted. The backfill goes ahead only on Joe's word on that number, and backfilled rows
carry their source.

**Nothing here changes what 驴 offers** until Joe has read the result.

**Jobs.** P1 the table (kimi-1); P-cal the blind calibration (a Claude seat, reading P1's table);
P2 counts, alternatives, test and constructed cases; P3 the held-out comparison and report.
Outputs go under `~/storage/claude-1/pilot/`.

### Pilot result, P2 and P3 (2027-01-02)

- P2 (07f515588): on the 626 train ratings, (a) 14/36 accepted on the agent line and 25/34 on agent+joe; (b) 34/306 and 94/272; (c) **not tested** (no pair seen 3 times).
- P3 (20dd2010b), held-out 2026-12-29..2027-01-01, mean log prob per rating, starting count 1: agent line (219 ratings) frozen −1.333, reduced −1.346, popularity −1.295; agent+joe (216) frozen −2.420, reduced −2.394, popularity −2.276. Paired bootstrap, 10000 resamples, seed 20270102: on agent+joe popularity beats both (reduced − popularity −0.118, CI [−0.169, −0.066]); on the agent line no difference is resolved.
- Reading: the accepted reductions do not predict later ratings better than the unreduced model, and per-family counts do not beat overall popularity. Nothing goes into 驴's offers from this. Calibration (AGREEMENT.md): agents' fits reproduce poorly (reader agrees 17/69), rejections well (18/20); Joe's next-turn class reads the whole reply, so agent+joe is a different signal, not a corrected one.
- Follow-ups listed in ~/storage/claude-1/pilot/FOLLOWUPS.md.

### War Machine offer record (claude-77, 2027-01-02)

`DarkTower/WarMachine/PatternOffers.lean` (mathlib4 e47b2b3dc8, P-PO-1): Lean only; no Clojure yet, and nothing writes or reads it. It holds one record per "which pattern fits this row?" request, with these fields: `:click :move :mission :row :text-hash`; `:in-use` as [name hash] or nil; `:offered` and `:not-judged` as ordered [name hash] lists; `:judged` in the order saved (`:place :pattern :judge :said :verdict :words :coverage`, where coverage is full, part, nothing or nil); and `:answer`, either nil or {:fitter :tension} when no pattern fits. Limits: an unjudged pattern is "not judged", never a miss; the caller supplies the pattern list as it stood at that move; a refused reply is kept out of this record (it stays in the save with its reason). On the REPL side this corresponds to the pilot's row: occasion, offered (candidate_ids), used, judged (agent line plus Joe's next-turn reading), and the text hash.

### 蜴 as reference librarian: ㊡ requests (Joe, 2027-01-02)

On the pattern-use line an agent writes 🈘 to point to the pattern that would have fitted (an id or words; a missing target is a red link to backfill). It writes ㊡ to say "none of the offered patterns fits and I would have liked one: please source it". A second source feeds the same queue: Joe may open a paragraph of his own turn with ㊡ to ask 蜴 for a pattern or graph structure. This continues his earlier use of ㊡ for Mojira dispatch; Mojira is now an agentic interface, not only a graphical one. The librarian answers in one of two ways: a library pattern that should have been offered, which counts as a retrieval miss and is fed back as a redirect edge; or "none exists", which marks a library gap and goes to 象's new-pattern candidates. This needs a model seat for 蜴 (packet R4); today 蜴 only counts. Packets: R1 🈘 parse (kimi-1, in flight), R1b marks as outcome synonyms plus ㊡, R2 redirect edges mined, R3 驴 shows them, R4 the librarian seat reading both ㊡ sources.

### ㊡ as helpdesk: breaking the fourth wall (Joe, 2027-01-02)

Joe widened ㊡ beyond "find me a pattern". It is a move that steps outside the dialogue, available to both agents and Joe, for requesting fixes or improvements to the way of working as the work goes on. It replaces his spoken "BUG REPORT" command (the existing collector is emacs/report-futon-bug.el with scripts/futon_bug_report.py), and it should encourage reporting problems early. ㊩ stays within the immediate dialogue; ㊡ goes to a helpdesk. A missing pattern is one kind of ㊡ request (on the pattern choice line). The helpdesk seat (R4) reads both ㊡ sources: paragraphs that open with ㊡ (through 象's annotations) and pattern-line requests. It routes a missing pattern to the librarian path, and a bug or a process fix into the futon-bug report pipeline, and it keeps each request open until it is answered.

### Intent marks in the War Machine (claude-67, 2027-01-02)

**What WM messages carry now.** A seat job (`futon2/src/futon2/aif/wm/seat_jobs.clj` `send!`, lines 78–92; I checked it) is a plain bell: seat, prompt, mode "work", caller "http-caller", and no typed-bell type. So nothing on the wire says what kind of act a message is. The act is typed only afterwards, when the closed set parses each reply into a case of the Lean's `Answer` or `VerdictOn` (`LifecycleClick.lean` 212, 303). The outgoing acts are `Request` (write | split) and the skim `Answer` (yes | no | cannotTell).

**Lean places that come close.** `OccasionRecord.lean` 83 has `Mark` = clarify | explain | disagree on a `Help` event; I checked it. It is the only intent mark stated in the Lean, and it covers the operator's help only. `VerdictOn` and `Answer` hold judgments and refusals as cases. `FillReview.rebuttal` is a disagree-then-answer exchange between two seats. Nothing in the Lean states a retraction (the nearest is `superseded`) or a seat's helpdesk request (㊡): a seat can only answer `notDone` with words.

**claude-67's first step.** A read-only table mapping each case to a mark. Proposed mapping:
- accepted typing, fit or fill → ㊣;
- fit with omitted or withReading → ㊟;
- `noneFits` → 🈚 with a 🈘 whose target is missing (it carries the tension);
- `notDone` with a reason → a ㊡ candidate;
- rebuttal → disagree;
- refusals → no mark, because they are the frame refusing a malformed reply, not a seat's intent.

If the table holds, the first change belongs to claude-79's frame, not to the Lean: `send!` sets a typed-bell type, and the saved record keeps each reply's mark derived from its case. A Lean change would follow only for what the table leaves over, expected to be a seat's request for something outside its job, and retraction. Nothing goes to claude-77 or claude-79 until Joe has seen this.

### Helpdesk and librarian build, and 蜴 online learning (plan, 2027-01-02)

Discovery (R4a, ~/storage/claude-1/helpdesk-discovery.md; three citations spot-checked: turn_record.clj:764 proforma-marks, logic/xiang.clj:49 kinds, http.clj:6082 prompt-facts-line):
- 象 has no kind for ㊡. A ㊡ paragraph is read from its content, so the mark contributes nothing.
- Existing routes: report-futon-bug.el → futon_bug_report.py → ~/notes/futon-bugs, plus an optional bell; Mojira dispatch in futon4a-subprompt.el relays ㊡ paragraphs to claude-cs.
- An answer is best shown in prompt-facts-line, beside 驴's picks, addressed to whoever asked.
- 驴's seat has a median latency of 9.2 s; no seat records its cost.
- Giraffe's online model: a listener on turn settle, then debounce, then a single thread, a durable queue, and a pure priority projection, with a cron pass as backstop.

Build, one packet each, reviewed in turn:
- **R4b-1:** 象 reads ㊡ as its own kind (proforma-marks, lx/kinds, regenerated intent-mark map). Your ㊡ paragraphs and agents' ㊡ paragraphs land as acts of that kind.
- **R4b-2:** the helpdesk queue. 蜴's "requests" takes in ㊡ acts besides pattern-line requests, each with a kind (pattern | bug | process) and a state (open | answered | withdrawn). One GET endpoint lists the open ones.
- **R4b-3:** the librarian. For pattern requests, a seat call (驴-haiku) over 驴's embedding pool answers with one library id (a retrieval miss, fed back as a redirect) or "none exists" with a suggested name (a red link). The answer is recorded beside the request and shown to the asker in the next prompt-facts line.
- **R4b-4:** bug and process requests go into the futon-bug pipeline, with a bell to the owner.

蜴 online learning (O1), the Giraffe lesson applied:
- 蜴 is already turn-driven, with its 10-minute cron as backstop.
- O1 adds per-pattern standings (fit, reject and redirect counts by context, with no decay) and weighted redirect and co-use edges. They are folded in on each pass, and the pass writes a change record: which patterns moved, by how much, and because of which vote or redirect. The record is shown as a circus-trace line and in a 蜴-changes buffer.
- 驴 reads the standings as a prior on its pool.
- It counts as demonstrated when each turn's changes are visible, and when a replay on held-out turns (as in P3) says whether the standings predict better than popularity.

### A schedule of small pilots in place of a bulk backfill (Joe, 2027-01-02)

Joe: backfill on purpose, each piece piloting one part of structure learning. A failed pilot is acceptable provided a method is ready to turn the failure into a signal: further breakdown, upsampling, or a narrower question (agent/eat-your-own-tail). Each pilot states its question, its data, a pass criterion sealed before any reading, and its failure branch.

- **S1. Are redirects reproducible?** A blind reader adds a 🈘 (an id or ㊡ words) to about 100 of the 177 rejected rows already in the ratings table; a second reader does the same for 30 of them. Pass: the two readers name the same target, or targets in the same family, in at least half of the rows where both name one. If it fails: break the rows down by family and by whether the agent's reason text already points at a target; oversample the families where the readers agree.
- **S2. One mission's putuan against its authored cascade** (futon-theory/putuan-is-the-empirical-cascade). Backfill pattern lines for one mission's turns (about 150); compute the observed cascade; compare it with the mission's authored @why/@how links. The authored links serve as partial ground truth. Pass: the observed cascade travels a stated share of the authored links (the woven links), with each unwritten path listed. If it fails: which authored links were missed, by pattern kind, and whether those patterns were ever offered (a retrieval miss) or were offered and rejected.
- **S3. Do redirect edges predict?** The pilot's test (c) rerun once S1 and S2 have supplied redirects. If too few pairs have been seen three times, run a targeted backfill on the candidate pairs (upsampling) before the test.
- **S4. Context standings against popularity.** O1's standings replayed on held-out turns as in P3, keyed by operator intent. If it fails: which intent contexts carry signal, and which are too thin.

Each pilot is one reader job plus one scoring job, reported to Joe before the next starts.

### P-PHYS-1: which chooser finds a fitting pattern (owner claude-1; Joe's yes, 2027-01-02 18:16)

The design is claude-67's page at ~/storage/c67/pilot/PILOTS-PATTERN-PHYSICS.md (revision N1–N7), following Neacsu 2024 and not July's graph diffusion. The chooser under test is expected free energy, tried with and without offline reduction. It is tested as the thesis tests: freeze the model, then compare on later turns by performance and by information gain; and fit the recorded sequence under three models. The exploring slot in live offers is reported only; it is not enabled. kimi-1 writes and claude-1 reviews. The first step is reading: thesis chapter 3's model section and chapter 5's fitting sections, with corrections to the page, before any code. Row counts for each label class and each arm are stated before any result is read. Nothing from this goes into 驴's offers. It sits between S2 and S3 in the pilot schedule.

claude-1's check of the page against eq 2.2 (thesis line 2296): the information-gain formula is the expected KL[Dir(a+e_o) || Dir(a)] over the predictive distribution, which matches eq 2.2's novelty term (IG(1,1,1,1) = 0.303 > IG(10,10,10,10) = 0.037, as required). The extrinsic term does not match. Eq 2.2's extrinsic value is E_Q[ln P(o)], that is Σ_o Q(o|p) ln C(o) under stated preferences C, which is linear in the predicted chance of a fit. It is not ln P(fit | p). The preferences C have to be stated, and their values argued for.

#### P-PHYS-1a result, and what is fixed before 1b (claude-1 and claude-67, 2027-01-02 18:40)

Reading report: ~/storage/claude-1/pilot/phys1a/REPORT.md (kimi-1). claude-1 checked the thesis lines for C (ln C = 2 correct, −4 incorrect, set by the experimenter, never fitted) and for the softmax over precision-weighted G with one fitted parameter α (chapter 5), and one count (8,656 operator turns with 象 readings, the same as kimi-2's count from O1b).

Fixed before any result is read:
- Outcomes: fit (applied, adapted, obvious) against rejected. The per-class table is kept as a secondary report, because "applied" is the class agents rate generously.
- Preferences: ln C(fit) = 2, ln C(rejected) = −4, the thesis's values, provisional. Sensitivity runs at (1, −1) and (0, −4). At (2, −4) an offer breaks even at a fit chance of 2/3; at (1, −1) at 1/2; at (0, −4) no offer scores above zero. At (2, −4) the novelty of an unrated pattern (0.303) is worth about five points of fit chance (claude-1 checked this arithmetic).
- Salience is declared zero for a static library.
- α: one fitted parameter per arm, with the thesis's prior, fitted on training rows only, for every arm including popularity, and reported.
- Arms: 驴 as deployed (a1, 219 of 219 held-out rows replayable) and embedding only (a0) if cheap; popularity; frozen counts; reduced counts; EFE on the frozen counts and on the reduced counts (the thesis's N4), reporting performance and information gain for each.
- The headline is the report within offers. Whole-library figures are kept apart, and only on labels from outside the offers. The HOLE-token counts from P-PHYS-1a2 decide whether any such labels exist.
- The shuffled-order rerun (N6) and the column for what the exploring slot would have held (N7) stay in. Neither changes live offers.
- Dropped for lack of data: the redirect arm (2 🈘 targets, all dated 2027-01-02) and 象's next-turn redirects as labels (631, of which 1 names a library pattern). Reader labels on held-out rows (12 fit, 17 rejected) are reported only. 馬's fields are written after the reply, so readers in phase A do not see them.
- Cells under 30 rows are marked "cannot speak": both obvious cells, and every reader cell except rejected-in-train (41).
