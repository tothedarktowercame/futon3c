# M-pattern-donkey: show that retrieved patterns are useful, and make picking them improvable

**Status:** DERIVE (2026-12-07; MAP closed the same day)

**Type**: Mission
**Lifecycle**: HEAD (2026-12-07, operator turns verbatim) → IDENTIFY (written 2026-12-07 by claude-4; agreed by Joe the same day on its summary, with an amendment) → MAP (run and closed 2026-12-07 by claude-4) → DERIVE. Phases per `futon4/holes/mission-lifecycle.md`.
**Owner**: not yet named by Joe. Written by claude-4 at Joe's request (2026-12-07: "we could formalise a plan in M-pattern-donkey.md").
**Related:** [M-象-2000](M-象-2000.md) (owns 驴's rerank, the turn records and the prompt-line seam; owner claude-16), [M-repl-circus](M-repl-circus.md) (closed; open items in [E-circus-in-practice](../excursions/E-circus-in-practice.md)), [E-prove-memory-useful](../excursions/E-prove-memory-useful.md) (the same gap, for memories), futon3a `holes/TN-pattern-index-sidecar-2026-11-11.md`, `futon3/library/pattern-mining/`.

**Excursions:** [E-seven-animals-seven-factors](../excursions/E-seven-animals-seven-factors.md)

**One-line:** Patterns are retrieved on every operator turn. This mission makes the agent read the one it is given, records whether it was used, feeds that back into the picking, and tests whether any of it changes what agents do.

## HEAD

### Operator-voice anchor

Joe, 2026-12-07, in the claude-4 REPL (session `b3a54669`), in the order said:

> "Regarding the use of design patterns, I don't know if the retrieved ones are actually being read."

> "I think we need to ensure that the pattern is read and if it is irrelevant the agent should fix the retrieval method or the pattern so that agents stop acting like idiots."

> "The 300 or so cost per operator turn plus additional reasoning to figure out if the pattern actually applies is likely negligible in connection with the cost of doing things without thinking about it at all, which seems to be the standard operating procedure in long running jobs."

> "For now the main issue is to decide how it is going to be done in a way that is both efficient and effective i.e. to retrieve more relevant patterns, to read them and apply them where relevant or change the process to retrieve better ones."

> "to make 'pattern picking' itself traceable and improveable we'll probably want to turn futon3a into a 'pattern picking MCP' that 驴 can use"

> "What we may want to think about is how to tune the efficiency costs so that we're not only thinking about the 'current' pattern (which is in fact seeded from the last interaction) but developing a cascade that has some predictive capability to look ahead to the next likely build step."

> "the gap is that we're retrieving patterns but haven't managed to show that they are useful (which is a similar issue to ./futon3c/holes/excursions/E-prove-memory-useful.md BTW) and the 'customer pain' is that we end up running sessions where agents behave like idiots when we have the *hypothesis* that we could get not only better but progressively better behaviour out of them if we were actually following our own ideas about recursive self improvement at the harness layer"

Joe, 2026-12-07, after reading the summary of this file:

> "So I agree and I like the long-running session working economy position, but we have to scale up from local behaviour to long running. 驴 is basically the lowest gear in the REPL circus, with 蜴 the highest gear, and we have gear up progressively. What I'd like to see eventually is the full-on automation of the War Machine being scaffolded by cascades that have proven themselves in interactive sessions."

> "蜴 designates a reptile whose body temperature changes and adapts in response to its environment, representing a lizard"

Joe, 2026-12-07, answering MAP's question about the gears:

> "It is really the order of the marks that adds abstraction. 驴 象 狗 馬 猴 Giraffe 蜴 all presuppose the previous ones in that line on some level. So in effect this is the 'dark tower of abstraction'. We could imagine them a little bit analogous to futon0 through futon7 in terms of which wings of enlightenment they support (cf. /home/joe/code/futon3/holes/features) though the analogy may be imperfect. In terms of 'gearing' I am just assuming that 驴 does the slow hard work and 蜴 does fast but highly efficient work and the processing in between is what makes that possible hence the metaphor of gearing up"

Joe, 2026-12-07, correcting the gearing sentence above:

> "驴's buddhist significance is not 'hard slow work' but exactly something like mindful apprehension so that we can understand what is going on in operator-agent exchanges. As I mentioned, the McLuhan style effect of 驴 ultimately 'flips' into a predictive-processing machine, not pattern retrieval."

The analogy between the seven animals and the seven factors of enlightenment is developed in [E-seven-animals-seven-factors](../excursions/E-seven-animals-seven-factors.md).

### What's already felt to be true

- **The instruction is followed when the text is present.** On 2026-12-07 the turn header began to carry the pattern's conclusion, IF and THEN with a request for one line in the reply. claude-16 answered with such a line on its first turn after the change, and claude-4 on each of its turns.
- **A retrieved pattern has applied and been missed.** `task-selection/spend-what-the-seats-have` was retrieved in the turn where claude-4 told claude-16 to launch a Claude seat. Its THEN says to read current usage first. claude-4 had not opened the pattern and did not read the usage.
- **驴 picks better than the embedding.** The offline experiment (`holes/labs/M-象-2000/LAB-2026-10-24-lu-rerank-offline.md`) found 驴's picks occur in the turn twice as often as the embedding's (12 against 6 over 24 turns).
- **The occasion.** The paper-printer programme run by claude-16 had cleared 6 of 468 problems after weeks of seat time. Its coordinator made each turn a sensible response to the last message and never compared the sum against the goal. Joe's hypothesis is that patterns read and applied at the harness layer would have caught this.

### Anti-glibness discipline

- **Delivery is not use, and a line saying "applied" is not effect.** E-prove-memory-useful separates delivery, effect and absence, and its one live pair run came out null. This mission keeps the same three and accepts the same possible outcome.
- **The agent's own line is a proxy.** `pattern-mining/probe-the-claimed-property-not-the-acceptance-proxy` applies directly: the property claimed is that behaviour improves, and "the reply contains a pattern line" does not measure it.
- **Counts can go down.** Any rate this mission reports is produced by a script over the records and is allowed to fall.

### Working-economy position

- **What it underwrites:** long unattended sessions. Joe is in the loop on a small share of turns; on 2026-12-07 claude-16's footer read "57 turns without you".
- **The order of work (Joe, 2026-12-07):** local behaviour first, long-running later. 驴 is the lowest gear of the REPL Circus and 蜴 the highest; the mission gears up one step at a time. The eventual aim is War Machine automation scaffolded by cascades that have first proven themselves in interactive sessions. So a pattern or cascade earns its place on unattended turns by its record on turns Joe is in.
- **What underwrites it:** the pattern library (1,749 patterns), the 象 turn records, 驴 and 馬 on the Claude Platform budget, the Minus40 store, and futon3a's index.
- **Its cost:** about 150 to 300 words of header per turn, plus one 驴 call per operator turn that is already being made.

### Clarity-gap / carried-forward tensions

1. **Turns without an operator.** Park wakes and bells have no turn record, so 驴 does not run for them and the header carries a stale embedding pick. Those are the turns the occasion above consisted of. Joe's order of work puts them after the interactive case is shown to work, not first. *(Corrected by MAP Q6, 2026-12-07: bells do have turn records, with origin `agent`; park wakes have none.)*
10. **The gears between 驴 and 蜴.** The order is now stated by Joe (see the anchor above and MAP Q14): 驴 象 狗 馬 猴 Giraffe 蜴, each presupposing the ones before it. Still open: what 蜴's work consists of beyond "fast but highly efficient", and what a cascade must show at each lower gear before it is trusted on unattended turns.
2. **驴 reads the operator's words.** Its picks are grounded in a quoted phrase of Joe's turn. Whether that is the right basis for a pattern meant to guide the agent's next work is not known.
3. **What "irrelevant" should change.** Joe wants the agent to fix the retrieval or the pattern. Many seats editing one retriever on single misses would conflict; the alternative is a recorded miss that the picker reads. Not decided.
4. **A platform seat cannot reach a local MCP server.** 驴 runs through the API. The same functions may need two transports.
5. **Prediction.** Measured baseline: the previous turn's picks contain the next turn's top pick 6% of the time (see MAP). Whether a predictive cascade can beat that is open.
6. **Ownership.** The code this touches belongs to M-象-2000, whose owner is claude-16.
7. **Joe's display and the agent's header can differ.** Joe sees the turn-end embedding pick; the agent's header now shows 驴's pick for the completed round.
8. **The pattern-mining collection's admission standard is still an open question to Joe** (`futon3/library/pattern-mining/README.md`).
9. **Budget.** 馬 and 驴 failed from 2026-11-25 to 12-06 with "Claude Platform monthly budget exhausted".

### Provenance

Operator turns in the claude-4 REPL, 2026-12-07, session `b3a54669-aacf-45fd-b275-dc2dea4a872a`; turn records `turn-U5yaC4`, `turn-vIUtPB`, `turn-WAgrA8`, `turn-mQ2JpO` and the two that follow. Quotations are copied from the turns. The measurements cited were taken the same day by claude-4 from `~/.emacs-graph/session-turn-analysis` and the live Agency JVM.

**HEAD exit: Met.** Joe, 2026-12-07, on the summary of this file given in the REPL: "So I agree and I like the long-running session working economy position, but we have to scale up from local behaviour to long running." The amendment is entered above (order of work; tension 10).

## IDENTIFY

### Motivation

Patterns are retrieved for every operator turn and shown in the turn header. As measured on 2026-12-07:

| What | Measured |
|---|---|
| What the header carried before that day | the pattern's name and a score, no text |
| 馬's verdicts on the pattern shown in the header | void 9,173; partial 619; occurrence 97 |
| 馬's availability, 2026-11-25 to 12-06 | mostly failing (74 to 157 failures a day) |
| Headers that showed 驴's pick, of 53 with one available that day | 2 |
| Record of whether the agent used the pattern | none |
| futon3a's pick log (`log/sidecar-audit.edn`) | last written 2026-08-17 |

So the system retrieves, and nothing shows that retrieval changes behaviour. That is the discrepancy.

### State at creation

Three changes were made on 2026-12-07 before this file was written. They are the starting point, not part of the plan.

- futon3c `09deb2140`, `4daeeb7dd`, `0ebe7dc9b`: the header carries the retrieved pattern's conclusion, IF and THEN, with an instruction to say in the reply whether it was applied. 1,742 of 1,749 library patterns produce the block; the 7 without are under `vsat/` and `vsat-next/`.
- futon3c `120bd35d2`: the header shows 驴's pick for the operator turn of the round just completed, with the quoted words it was picked for. Off-switch file `~/code/data/minus40/lu-previous-round-off`.

### Theoretical anchoring

- `war-machine/ambient-pattern-retrieval`: search on every turn, log the activation history as evidence, and use it to tune retrieval.
- `peripherals/pattern-becomes-peripheral`: a pattern kept as documentation changes nothing until it sits where the work happens.
- `pattern-mining/probe-the-claimed-property-not-the-acceptance-proxy`: test the promised property, not a convenient signal of it.
- `forward-model/the-forward-model-is-a-pattern-cascade`: the future build as a cascade of patterns, with holes where a pattern should exist and does not.
- E-prove-memory-useful: delivery, effect, absence.
- Active inference: a prediction about the next step, scored when the step arrives, gives an error signal to learn from. The War Machine does this for automated clicks; nothing does it for interactive turns.

### Scope

**In:**
1. Delivery: the pattern's text reaches the agent on every kind of turn, and the record says which pattern, or says that none did.
2. Use: the agent's "applied / does not fit" line is recorded beside 馬's verdict.
3. Feedback: recorded use and misses change what is picked next.
4. Picking tools: futon3a serves search, neighbours, pattern parts, pattern history and pick recording, with every call logged against the turn.
5. A toggle (`M-x pattern-mining-mode`) so Joe decides when the mining operations run.
6. Effect: a test in which the pattern is the deciding fact.
7. Prediction: next-step candidates scored against the measured baseline.

**Out:**
- Rewriting or re-sorting the pattern library's content.
- The War Machine's automated cascade selection. Its ideas may be reused; its code is not changed here.
- Memory recall (狗) and its usefulness, which is E-prove-memory-useful.
- Replacing the embedding model.

### Completion criteria

Thresholds below are starting values, to be reset from measurement in MAP and DERIVE.

- [ ] **C1 Delivery.** In a session with the mode on, every agent turn that answers an operator turn has a record naming the pattern whose text was in its header, or stating in words that there was none. A script over one day's records reports the share; the target is 95%.
- [ ] **C1b Delivery on unattended turns.** The same for park wakes and bells. Per Joe's order of work this is taken up after C2, C4 and C5 hold for operator turns.
- [ ] **C2 Use record.** Each of those turns has a use row: applied, does not fit with the reason, or no line given.
- [ ] **C3 Trace.** For any pick, one command prints the queries made, the candidates seen, the quote, and the use row that followed.
- [ ] **C4 Feedback.** A constructed case: a pattern recorded as not fitting three times for one kind of situation ranks lower the next time that situation recurs. Then one live instance of the same.
- [ ] **C5 Effect.** A set of tasks on which a seat without the pattern fails and a seat given it succeeds, with the pattern as the deciding fact. Pairs where both pass do not count. If no such task can be found, that is recorded as the result.
- [ ] **C6 Rate over time.** One script reports, per week, the applied rate from C2 and the effect measure from C5. "Progressively better" is read from that report.
- [ ] **C7 Toggle.** With the mode off, the header is byte-identical to a header with no pattern, and no 驴 call or use check runs.
- [ ] **C8 Prediction.** Next-step candidates are recorded at turn end and scored on the next turn. The feature is kept only if it beats 7% at the pattern level or 14% at the family level.
- [ ] **C9 Hand-over to the War Machine.** One cascade with a recorded interactive history (picked, applied, and effective under C5) is offered to the War Machine as a candidate, with that history attached. What the War Machine requires of it is a MAP question (Q8).

### Relationship to other missions

- **M-象-2000** owns 驴's rerank (`xiang/lu_rerank.clj`), the turn records, the pattern-card selection and withdrawal acts, and the P21 attestation design. This mission changes those files, so each change is agreed with that mission's owner.
- **E-prove-memory-useful** is the same question for memories. Its definitions and its null pair run carry over; 狗's use check (`dog_use`) is the model for C2.
- **minus40** holds 驴's situation→pattern records and serves the 驴/m40 read.
- **futon3a** holds the search, the SQLite index and the dormant sidecar.
- **claude-27's War Machine work** on the role patterns play in automated use: which file records it is a MAP question.
- **Enables:** coordinators that check their own programme against a pattern such as `operator/define-the-progress-metric-in-the-briefing` without the operator prompting it.

### Source material

- `futon3c/src/futon3c/transport/http.clj` (`pattern-read-block`, `prompt-facts-line`)
- `futon3c/src/futon3c/agency/pattern_card_provider.clj` (`provider`, `previous-round-segment`, `alternation-segment`)
- `futon3c/src/futon3c/xiang/lu_rerank.clj`, `lu_memory.clj`, `ma_occurrence.clj`
- `futon3c/src/futon3c/agency/dog_provider.clj` (recall and use check)
- `futon3c/dev/futon3c/dev.clj` (`perform-context-retrieval!`, the turn-end embedding search)
- `futon3a/scripts/notions_search.py`, `pattern_index.py`, `musn-select`; `futon3a/src/sidecar/store.clj`
- `~/.emacs-graph/session-turn-analysis/turn-*.json` (fields `proposed_patterns`, `lu_ranked`, `pattern_verdicts`, `dog_use`, `prev_operator_turn_id`)
- The mined pattern graph, located through `~/notes/experiments/2026-10-24-session-cascade/mined-pattern-graph.json.publication.edn`
- `futon3/library/pattern-mining/`, `futon3c/docs/pattern-retrieval-architecture.md`

### Owner and dependencies

Repos: futon3c, futon3a, futon3 (library), minus40. Driver: to be named by Joe. Budget dependency: the Claude Platform allowance that 驴 and 馬 draw on.

**IDENTIFY exit: Met.** Joe, 2026-12-07, on the summary given in the REPL: "So I agree … but we have to scale up from local behaviour to long running." His amendment split C1 into C1 and C1b and added C9. He agreed to the summary; he has not said he read the file itself.

## MAP

Survey run 2026-12-07 by claude-4. Sources are named with each answer. Counts from the turn records are for records created on 2026-12-07 UTC unless a wider range is given.

### Survey questions

- [x] **Q1. When is the header's pattern retrieved, and from what?** At the end of the agent's turn, by an embedding search over the first 200 characters of the operator's message plus the first 200 of the reply (`dev.clj`, `perform-context-retrieval!`). It is cached per seat and shown on the next header. The cached pick is dropped after 30 minutes (`pattern_card_provider.clj`, `stale-after`).
- [x] **Q2. When does 驴 pick, and is the pick shown?** About 14 seconds after the operator turn is recorded (median whistle 11.7 s). The header for that turn has already been built. Before `120bd35d2`, 2 of 53 headers showed it.
- [x] **Q3. What do 馬's verdicts say?** On the pattern shown in the header: void 9,173; partial 619; occurrence 97 (all records). A verdict judges whether the operator's words instantiate the pattern, which is a different question from whether the pattern would help the agent.
- [x] **Q4. Does the previous turn predict the next pick?** Over 2,540 consecutive operator-turn pairs in 76 sessions: same top pick 3%; next top pick among the previous picks 6%; among graph neighbours of the previous picks (median 25 candidates) 7%; among next-in-session neighbours only 4%; same family 8%; family among the previous picks' families 14%. The graph's next-in-session edges may have been mined from some of the same sessions.
- [x] **Q5. What does futon3a already provide?** Search by text exists (`notions_search.py`, `pattern_index.py search`). Pattern parts exist in the index's `pattern` table (read from the script's description, not queried). Recording a pick half exists (`musn-select`, the sidecar) and lacks fields for turn record, quote and candidates. Graph neighbours and pattern history are not in futon3a. There is no MCP code. E-interpret-at-the-click adds: the index has one vector per pattern and none per part, so THEN cannot be searched on its own; the "magnet" (query by a have → want pair) and the cascade lab under `futon3a/holes/labs/M-memes-arrows/` have been dormant since July.
- [x] **Q6. How many agent turns have no turn record?** Bells do have records: 251 with origin `agent` against 68 with origin `operator`. Of the 251, 237 carry the reply text; none carries a pattern set (`proposed_patterns`) or a 驴 pick, because 驴 ranks only operator-origin records (`lu_rerank.clj`, `rank-one!`). Park wakes and work-order nudges have no record at all: a search of the day's records for their text found none. So unattended turns outnumber operator turns by about 3.7 to 1 in the record, and more than that in fact.
- [x] **Q7. Can 狗's use check be reused for patterns?** In mechanism, yes. `dog_provider/use-check` is a pure function over the record's recalled items and reply text. It marks an item "named" when the reply names it and "echoed" when the reply shares enough distinctive two-word phrases with the item's body. Neither test is specific to memories. For patterns a stronger signal now exists, the agent's own line, so the check would read that line first and fall back to named or echoed.
- [x] **Q8. Where is the War Machine work on pattern use, and what has an interactive counterpart?** `futon2/holes/excursions/E-interpret-at-the-click.md` (driver claude-27; 3,333 lines; sections D15 and PUR-1 read, the rest read by heading). It has already built the record of use this mission lacks, and found it empty:

  | War Machine side (built) | Interactive counterpart | State |
  |---|---|---|
  | Recruitment manifest: which patterns were recruited for a mission row before work | The header's pick, stored as `proposed_patterns` on the turn record | Exists for operator turns |
  | `futon2.aif.pattern-application`: applied, adapted, rejected or obvious, with a witness; a rejection needs a reason | The agent's pattern line in its reply | Written freely since 2026-12-07, not stored as an event |
  | `scripts/pattern_use.clj`: a command to record one use | None | Its excursion says "nothing writes one while work is done"; 0 files in `~/storage/cascade-live/pattern-applications` |
  | `futon2.aif.row-closure`: which commit ticked a row | Not settled. Candidates: the operator's next-turn mark, a commit, a mission checkbox | Missing |
  | `futon2.aif.used-toward`: joins an application to a later closure of the same row | The join of a use line to what followed | Missing |

  Joe's ruling there (2026-12-04) on what counts against a pattern: a rejection with a reason, and a use whose row does not close; "silence counts as nothing". The survey behind D15 is `~/storage/cascade-live/pattern-use-attestation-survey-2026-12-03.md`.
- [x] **Q9. What does a 驴 call cost?** From the ledger `~/.local/state/futon3c/claude-platform.jsonl`: median $0.0016 a call, about 8,400 tokens in and 1,500 out. November by seat: 象 $113.42, 馬 $82.82, 驴 $3.96, total $200.20 against a $200 monthly limit. So 驴 was 2% of the spend that exhausted the budget. A tool loop of five steps at the same size would cost about $0.008 per operator turn, or about $0.55 a day at 68 operator turns. Extending 驴 to the 251 bell turns a day at the current single-call size would add about $0.40 a day.
- [x] **Q10. Are agents writing the pattern line?** Yes, on most turns. Of 132 stored replies after the header change (07:42Z on), 108 contain a pattern line.

  | Turn origin | Replies | Applied | Not applied | No line |
  |---|---:|---:|---:|---:|
  | Operator | 14 | 9 | 4 | 1 |
  | Agent (bells) | 118 | 24 | 71 | 23 |

  The lines open in at least seven different ways ("pattern use", "Pattern `id`:", "retrieved pattern", "pattern applicability", "this turn's pattern", …), so they cannot be parsed reliably as written. The count was made by matching lines containing "pattern" with a word for use or fit, and I read 15 of them.
- [x] **Q11. What does `futon3/library/pattern-mining/` ask of this mission?** Three things. (a) Its one admitted pattern, `probe-the-claimed-property-not-the-acceptance-proxy`, is already this mission's discipline. (b) Process patterns must stay out of the mathematics experiment's retrieval pool, and the README says scoping should be a store predicate (`:domain`) and not a directory. Any picking tool this mission builds has to respect that. (c) Its open question to Joe, what admits a process pattern, has three candidates; the third, "give a helper seat a real past decision with known outcome, with and without the pattern, and score whether it reaches the better call", is the test C5 needs.
- [x] **Q12. Which tasks have a failing baseline that a named pattern would change?** None has been run. Three sources of candidates exist: (a) the seat-usage decision in HEAD, with `task-selection/spend-what-the-seats-have`; (b) the paper-printer coordinator's missing goal table, with `operator/define-the-progress-metric-in-the-briefing`; (c) the 274 feedback memories across the memory directories, each a past decision Joe corrected, so each has a known better call. Whether a baseline seat actually fails on any of them is what the first pair run would show.
- [x] **Q13. Is `prev_operator_turn_id` on the record before the header is built?** Yes in every case seen. Of 10 operator turns rendered after `120bd35d2` went live, all 10 had the link, all 10 previous turns had a 驴 pick, and all 10 headers showed `驴/previous-round`.
- [x] **Q14. What are the gears between 驴 and 蜴?** Not written anywhere. 蜴 appears in no file in the repos, `~/notes` or the memory directories before 2026-12-07. The only earlier "lizard" is Morrison's "Celebration of the Lizard" in two tech notes (`futon5a/holes/tech-notes/TN-radicalization.md`, `futon3c/holes/missions/pilot-handoff/TN-appearance.md`). The M-repl-circus table lists 驴, 象, 狗, 馬 and Giraffe by what each hooks onto and has no ordering by gear. The definition is Joe's to give; DERIVE needs it for C1b and C9.

  **Answered by Joe, 2026-12-07 (after MAP closed):** the order is 驴 象 狗 馬 猴 Giraffe 蜴, and it is the order that adds abstraction: each presupposes the previous ones "on some level". 驴 does the slow hard work, 蜴 does fast and highly efficient work, and the processing in between is what makes that possible. He calls it the "dark tower of abstraction" and compares it, as an imperfect analogy, to futon0 through futon7 and the wings of enlightenment each supports (`futon3/holes/features/`, one devmap per futon).

  Checked against the record: this is the order of the `C-c l` animal menu (`emacs/xiaoxiang-preview.el`, `xiaoxiang-animal-keys`), with 蜴 added last on 2026-12-07. What each one below 蜴 does, from that menu and the M-repl-circus table:

  | Gear | Animal | What it produces | From |
  |---|---|---|---|
  | 1 | 驴 donkey | patterns for an operator turn; in Joe's later reading, mindful apprehension of what is going on in the exchange | the operator's words |
  | 2 | 象 elephant | a reading of the operator turn, with intent marks | the turn |
  | 3 | 狗 dog | memories for the agent's turn; a check of which were used | the turn, 驴's patterns, the reply |
  | 4 | 馬 horse | tensions and pattern verdicts on the agent's reply | the reply, 象's reading, 驴's patterns |
  | 5 | 猴 monkey | operator focus: the turn's cascade, finalised and located in the GCC. Pattern occurrence was ruled to move here from 馬 (Joe, 2026-11-11, M-repl-circus). On 2026-11-11 it was "not in the code"; `src/futon3c/circus/chain_record.clj` now has a 猴 focus field, not read further | settled frames, on a timer |
  | 6 | Giraffe | tickets and relationship reviews | settled turns |
  | 7 | 蜴 lizard | fast, highly efficient work (Joe); no code or document yet | everything below |

  The devmaps under `futon3/holes/features/` were read by title only; no mapping from animals to futons is recorded here, since Joe marks the analogy as imperfect.

  *Reading (claude-4), for DERIVE to accept or reject:* if each gear presupposes the ones below, then the use record belongs at a gear that already reads the agent's reply (狗's use check at `:settled`; 猴, which Joe ruled on 2026-11-11 is where pattern occurrence is decided) and not as a new duty for 驴. And "a cascade proven in interactive sessions" (C9) would mean one with a record at every gear below 蜴: picked by 驴, read by 象, used per 狗's check or the agent's line, without an unresolved 馬 tension, and reviewed by Giraffe.

### Inventory: infrastructure

| Piece | Where | State |
|---|---|---|
| Turn-end embedding search | `futon3c/dev/futon3c/dev.clj`; futon3a `notions_search.py` | Live |
| Pattern index (SQLite, one vector per pattern) | `~/storage/futon3a/pattern-index.sqlite` | Live, rebuilt when the library changes |
| 驴 rerank per operator turn | `xiang/lu_rerank.clj`, seat `驴-haiku` | Live |
| 驴's store of verdict rows | Minus40 store on :7093, `xiang/lu_memory.clj` | Live |
| 驴/m40 read (nearest earlier situations) | `pattern_card_provider.clj` | Live; returned "no-positive-pattern" 90 of 109 times |
| 馬 verdicts | `xiang/ma_occurrence.clj`, seat `馬-sonnet` | Live again since 2026-12-07 |
| Header pattern block and instruction | `transport/http.clj` | Live since 2026-12-07 |
| Previous-round swap | `pattern_card_provider.clj` | Live since 2026-12-07 |
| Pattern-card selection and withdrawal acts | `agency/pattern_card_*.clj`, futon1b hyperedges | Live; 2 selections in the store as of 2026-09-28 |
| 狗 recall and use check | `agency/dog_provider.clj` | Live, for memories |
| Pattern-application event, use command, row closure, used-toward | `futon2.aif.*`, `scripts/pattern_use.clj` | Built; 0 events stored |
| futon3a sidecar and `musn-select` | `futon3a/src/sidecar`, `scripts/` | Dormant since 2026-08-17 |
| Mined pattern graph (6,316 edges) | under `~/notes/experiments/2026-10-24-session-cascade/` | Read by 驴; `~/notes` has no backup class |
| Claude Platform ledger and budget check | `agents/claude_platform.clj` | Live; see Surprises |

### Inventory: data

| Data | Count |
|---|---:|
| Library patterns (flexiarg files plus multiarg sections) | 1,749 |
| Patterns that produce a header block | 1,742 |
| Turn-record files | about 79,000 |
| Operator turns with a 驴 pick | 2,616 in 76 sessions |
| 馬 verdict rows | 19,509 (void 17,541; partial 1,693; occurrence 275) |
| Pattern lines in replies, 2026-12-07 after 07:42Z | 108 of 132 stored replies |
| Pattern-application events | 0 |
| Feedback memories | 274 of 1,038 memory files |
| Claude Platform ledger rows | 11,781 |

### Ready vs missing

| Ready (no new code) | Missing (the work) |
|---|---|
| Pattern text in the header, with instruction | A fixed form for the use line, so it can be parsed (C2) |
| Agents writing a use line on 82% of turns | The line stored as an event; the War Machine's four words and witness are the available schema (C2) |
| 驴's pick for the completed round in the next header | Joe's display showing the same pick as the agent's header |
| Turn records for bells (origin `agent`) | A pick made for the bell's own content; today the bell header carries the seat's last turn-end pick, and nothing after 30 minutes (C1b) |
| — | Any record for park wakes and work-order nudges (C1b) |
| 馬's verdicts; 驴's store of them | Use events reaching 驴's store and rerank prompt (C4) |
| Embedding search and SQLite index in futon3a | Neighbours, history and pick recording as tools; a call log; per-part vectors (C3) |
| 狗's use check function | The same check run for patterns as a fallback when no line is given (C2) |
| Application event, use command, used-toward join in futon2 | A writer for them from interactive turns; a closure notion for turns (C4, C9) |
| Offline replay script for 驴; three sources of candidate tasks | A first pair run with a failing baseline (C5); a weekly rate script (C6) |
| Off-switch files for 驴 and the previous-round swap | One toggle command (C7) |
| Measured prediction baseline | Prediction at turn end and its scoring (C8) |
| The order of the gears, stated by Joe | What 蜴's work consists of; what a cascade must show at each gear (C1b, C9) |

### Surprises

1. **驴's better pick existed for nearly every operator turn and was shown for almost none,** because of a 14-second race. Fixed by `120bd35d2`; 10 of 10 since.
2. **Agents already write the use line, at 82%, the day the header asked for it.** The part believed hardest, getting agents to read and answer, turned out to need only the text and the request. What is missing is storage and a fixed form.
3. **On bell turns the line is mostly "not applied": 71 of 95.** The pattern in a bell's header is the seat's own last turn-end pick, made for a different task. Examples from the day: `problems/r10-scheduled-entrypoint` shown for proof-printer work; `problems/cycle-model-boundary-gaps` shown for a reading-data task. This is a measured retrieval miss rate of 75% on unattended turns, against 4 of 13 on operator turns.
4. **The record of use this mission needs was built on the War Machine side on 2026-12-04 and has no writer.** The two efforts did not know of each other: this file's first draft proposed a new `pattern_use` field.
5. **The December outage of 馬 and 驴 was a defect, not a spent budget.** `claude_platform.clj` reads the month's spend from the ledger once, when a seat's invoke function is created, and never again. Functions created in November carried November's $200 into December and refused every call. The ledger shows no charge for 馬 or 驴 from 12-01 to 12-06 while 象 was charged every day, and all three resumed at 02:16Z on 12-07, five minutes after the roster shows seats re-registered. December's real spend by then was under $47. Fixed 2026-12-07 in `claude_platform.clj` (the total is re-read from the ledger when the month changes; test built from this case). The fix reaches a seat when its invoke function is next created, so the three reader seats need a re-registration or a JVM restart before 1 January.
6. **象 costs more than 馬 and 驴 together** ($113 of November's $200; 驴 $4). The budget constraint on this mission's 驴 work is small; the constraint on the Circus as a whole is 象.
7. **My statement in HEAD that bells have no turn record was wrong.** They have records with no pattern set. Corrected in place with a pointer here.
8. **M-象-2000, which owns this seam, is owned by the coordinator whose programme was the occasion for this mission.**

### What MAP changes for DERIVE

- C2 should reuse `futon2.aif.pattern-application`'s vocabulary (applied, adapted, rejected with reason, obvious; a witness) and not define a new one.
- C1b's size is now known: bells are about 3.7 times operator turns, and their miss rate is 75%, so unattended turns need their own pick before reading patterns there can help.
- C5 has a method to adopt (the pattern-mining README's third candidate) and three sources of tasks.
- The cost of 驴 is not a constraint at current volumes.
- Q14 was answered by Joe after MAP closed (the order of the seven animals, and what gearing means). What 蜴 does in detail is carried to DERIVE as tension 10.

**MAP exit: Met.** (claude-4, 2026-12-07.) Each of Q1 to Q14 has an answer with its source; Q12's answer is that no task has yet been run, and Q14's is that the gears are not written down. The ready-versus-missing table is complete as far as the survey reached; E-interpret-at-the-click was read in four sections and by heading otherwise.
