# M-pattern-donkey: show that retrieved patterns are useful, and make picking them improvable

**Status:** OPEN — DERIVE, second pass (2026-12-08). ARGUE and two days of piloting sent the design back; the design to implement is the section "DERIVE, second pass"

**Type**: Mission
**Lifecycle**: HEAD (2026-12-07, operator turns verbatim) → IDENTIFY (written 2026-12-07 by claude-4; agreed by Joe the same day on its summary, with an amendment) → MAP (run and closed 2026-12-07 by claude-4) → DERIVE (closed 2026-12-07) → ARGUE (2026-12-07 to 12-08) → back to DERIVE (Joe, 2026-12-08). Phases per `futon4/holes/mission-lifecycle.md`.
**Owner**: not yet named by Joe. (On 2026-12-09 two messages arrived that were "Joseph Corneli" and then "Search"; claude-4 first read the name as filling this field, then withdrew that reading as the pair looks like text typed into the wrong buffer.) Written by claude-4 at Joe's request (2026-12-07: "we could formalise a plan in M-pattern-donkey.md").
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
- [ ] **C1b No pattern on turns without an operator side.** *(Reversed 2026-12-08. It read: "Delivery on unattended turns. The same for park wakes and bells." Joe, 2026-12-08: a frame without an operator-side turn "can be ignored in this analysis, and indeed, shouldn't have a pattern retrieved to model it".)* The header of a bell, park wake or work-order nudge carries no pattern block; a count over one day's records shows none.
- [ ] **C2 Use record.** Each of those turns has a use row: applied, does not fit with the reason, or no line given.
- [ ] **C3 Trace.** For any pick, one command prints the queries made, the candidates seen, the quote, and the use row that followed.
- [ ] **C4 Feedback.** A constructed case: a pattern recorded as not fitting three times for one kind of situation ranks lower the next time that situation recurs. Then one live instance of the same.
- [ ] **C5 Effect.** A set of tasks on which a seat without the pattern fails and a seat given it succeeds, with the pattern as the deciding fact. Pairs where both pass do not count. If no such task can be found, that is recorded as the result.
- [ ] **C6 Rate over time.** One script reports, per week, the applied rate from C2 and the effect measure from C5. "Progressively better" is read from that report.
- [ ] **C7 Toggle.** With the mode off, the header is byte-identical to a header with no pattern, and no 驴 call or use check runs.
- [ ] **C8 Prediction.** Next-step candidates are recorded at turn end and scored on the next turn. The feature is kept only if it beats 7% at the pattern level or 14% at the family level.
- [ ] **C10 A developing model of the session.** *(Added 2026-12-08 from Joe's question "whether this system is indeed able to build a model of the 'design' that is being created interactively in a session or not".)* For a session, a graph of its patterns that grows frame by frame and a narrative that is revised as it grows, both viewable on demand. Test: replayed over a past session at four points, the narrative's statement of what the session is about, read by Joe, is right at the last point and visibly sharpens between the first and the last.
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
9. *(Found in DERIVE, 2026-12-07.)* **futon3c already has a writer for pattern outcomes, with the same four words, and it has never been called.** `turn-service/record-pattern-outcome!` (`a70fb143e`, 2026-10-31) records applied, adapted, rejected or obvious for a pattern on a settled turn. It refuses a pattern that is not in the turn's candidate sidecar and requires evidence ids in the witness. No turn record has a `pattern_outcomes` field. MAP's survey did not find it.
11. *(Pointed to by Joe in ARGUE, 2026-12-07: "futon3a had some preliminary notion of wants associated with it".)* **futon3a already has a store whose identity is a (have, want) pair, and a mission for scoring patterns by use.** MAP surveyed futon3a for retrieval (`notions_search.py`, `pattern_index.py`, the sidecar) and did not open either of these:
    - **The arrow store** (`futon3a/src/meme/`, `README-memes-and-arrows.md`, `meme.db`). An arrow runs from what is had to what is wanted and is identified by that endpoint pair, not by a record id; a second mint of the same pair unifies onto the first (`meme.identity/mint-or-unify!`). It has three statuses that only advance: `correlated` (observed to go together), `open` (the want is committed, the method absent: a sorry), `constructed` (a method exists). The store holds 17 arrows over 24 named endpoints, all written 2026-06-09 to 06-12. futon3c's `http.clj` requires `meme.arrow` and serves the store; `futon2.aif.rollout` reads it. This is the "arrow store" that `futon-theory/derive-exits-on-a-minted-sorry` names.
    - **M-pattern-posteriors** (`futon3a/holes/missions/M-pattern-posteriors.md`, open, last checked 2026-11-08). Its gap statement: "We write down which reasoning patterns we chose and how they turned out, but nothing ever reads those records to choose better next time." Built there: a per-pattern Beta(α, β) table rebuilt from records of which patterns a closed piece of work rested on (`pattern_posteriors.py`), used as a bounded multiplier in cascade construction (`cascade_construct.py`), with three stated invariants (neutral at the prior, multiplies a positive margin only, bounded). Its credit rule counts only the patterns actually used, and it found that with successes only the table cannot discriminate; failures have to be recorded.
10. *(Found in DERIVE, 2026-12-07.)* **A bell's turn record has no pick.** Of 376 records from the last 30 hours, only the 75 operator ones carry `proposed_patterns`, although bell headers show a pattern and bell replies answer it. The use parser therefore writes nothing for bells. This is invariant I2 failing on bells, and it belongs with D5.

### What MAP changes for DERIVE

- C2 should reuse `futon2.aif.pattern-application`'s vocabulary (applied, adapted, rejected with reason, obvious; a witness) and not define a new one.
- C1b's size is now known: bells are about 3.7 times operator turns, and their miss rate is 75%, so unattended turns need their own pick before reading patterns there can help.
- C5 has a method to adopt (the pattern-mining README's third candidate) and three sources of tasks.
- The cost of 驴 is not a constraint at current volumes.
- Q14 was answered by Joe after MAP closed (the order of the seven animals, and what gearing means). What 蜴 does in detail is carried to DERIVE as tension 10.

**MAP exit: Met.** (claude-4, 2026-12-07.) Each of Q1 to Q14 has an answer with its source; Q12's answer is that no task has yet been run, and Q14's is that the gears are not written down. The ready-versus-missing table is complete as far as the survey reached; E-interpret-at-the-click was read in four sections and by heading otherwise.

## DERIVE

Begun 2026-12-07 by claude-4 after Joe: "MAP is likely done enough that we could start to DERIVE and on that basis each turn is a micro-pilot". This is the first statement of the design. **It is superseded, where they differ, by "DERIVE, second pass" below (2026-12-08).** In particular D5 (bells), D7 (futon3a) and the store half of D4 are dropped there.

### How the work proceeds: each turn is a micro-pilot

Every round in a seat that shows a pattern is a small trial of the whole chain: which pattern was picked, whether its text helped, what the agent said about it, and what was wrong. A defect found in a round is rectified in that round or the next when it is small, and logged either way. The log is the section "Pilot log" at the end of this file. Deliverables and these repairs proceed together; the log is what makes the second visible.

A round's row records: the pattern shown and by which source; the use outcome in the four words; the defect found, if any (in the pick, the pattern's text, or the header); and what was changed.

### Entity types

| Entity | Identity | Source | Status |
|---|---|---|---|
| **Pick** | turn record id plus render index | written by the header render as `proposed_patterns` (pattern ids, ranked list, shown source, quote) | exists for operator turns; to be added for bells |
| **Shown text** | pattern id plus sha256 of the pattern's source at show time | the header block | new: the sha is not yet recorded on the pick |
| **Use** | turn record id plus pattern id | parsed from the agent's reply | new |
| **Tool call** | call id, with the turn record it served | futon3a picking tools | new |
| **Prediction** | turn record id of the round it was made in | 驴, at turn end | new |
| **Pilot-log row** | date and round | the working agent | new, in this file |
| **Want** | a stable name for what the turn was working on: mission id plus checkbox row text where there is one (`futon2.aif.row-id` computes the name) | *open*: nothing on a turn record names it today | new; added in ARGUE on claude-27's answer |
| **Cascade** | not stored: a connected piece of the graph whose vertices are wants and patterns and whose edges are applied or adapted uses | derived from Uses that name a Want, the way `futon2.aif.want-cascade` derives one from recruitments | new; derived, never authored |

A **Use** has: `pattern`, `outcome` (one of `applied`, `adapted`, `rejected`, `obvious`), `text` (the witness, or the reason), `source` (`line` when parsed from the fixed form; `named` or `echoed` when inferred by 狗's check; `none-shown`; `no-line`), and `at`. The four outcome words and the rule that a rejection needs a reason are `futon2.aif.pattern-application`'s.

### Relation types

- **shown-on**: Pick → turn record. Exists implicitly (the pick is a field of the record).
- **answers**: Use → Pick. One use per pick; a turn with a pick and no parseable line gets a use with source `no-line`.
- **weighed-by**: Use → 驴's store. A use becomes one situation→pattern record in Minus40, positive for `applied` and `adapted`, negative with its reason for `rejected`, and not counted for `obvious`.
- **led-to**: Tool call → Pick, for picks made through the futon3a tools.
- **scored-by**: Prediction → the next round's Pick.
- **used-toward**: Use → a closure. Defined on the War Machine side for mission rows. *Open* for interactive turns: see D6.

### Invariant rules

- **I1.** A header carries the instruction to read a pattern only when the pattern's text is beside it. (Holds; tested.)
- **I2.** Every header block has a Pick on the turn record naming the same pattern.
- **I3.** Every settled turn that had a Pick has exactly one Use. Absence is a typed source, never a missing field. (Holds for operator turns since `ef5bf2dbf`; bells have no Pick, see MAP surprise 10.)
- **I4.** A Use with outcome `rejected` has a non-empty text.
- **I5.** A Pick records the sha256 of the text shown, so a later reading can tell whether the pattern has since been edited. (Holds since `ef5bf2dbf`: `shown_text` on the render; tested by editing the file between two renders.)
- **I6.** With the mode off, the header is byte-identical to a header with no pattern segment, and no 驴 call, use parse or tool call runs.
- **I7.** The `Prompt:` line keeps its two existing forms (`retrieved, score …` and `驴 …`), which `scripts/turn_frames.py` and voxterm `xiang_cascade.py` read.

### Data flow

```
agent turn ends
  └─ embedding search (first 200 chars of each side) ──► cached pick for the seat        [exists]
operator turn recorded
  ├─ 驴 reranks, ~14 s ──► lu_ranked on this turn's record                               [exists]
  └─ header built at once:
        pick = 驴's pick on the PREVIOUS operator turn, else the cached embedding pick    [exists since 120bd35d2]
        block = conclusion / IF / THEN + the fixed-form request                           [exists since 136574a11]
        ──► Pick written to the record (to add: sha of the text shown)
agent replies, ending with:  Pattern <id>: <outcome> — <text>
turn settles
  ├─ 狗's post-hook (exists) ──► dog_use
  └─ use parse (new, same hook) ──► Use on the record
        └─ on the next 驴 store write (new) ──► situation→pattern record in Minus40
next operator turn
  └─ 驴 rerank prompt gains the session's recent rejections with their reasons (new)
```

### Design decisions

**D1. The use line has one fixed form, asked for in the header.**
IF agents are to report use, and on the first day 108 of 132 replies did so unprompted in format; HOWEVER they opened the line at least seven ways, which cannot be parsed, and a judgement by a second model would cost a call per turn and add its own error; THEN the header asks for `Pattern <id>: applied | adapted | rejected | obvious — <text>` and the parser reads exactly that; BECAUSE the agent that did the work is the only party that knows whether the pattern changed what it did, and a fixed form costs nothing. *Done 2026-12-07, `136574a11`.*

**D2. Uses are stored on the turn record first, in the War Machine's vocabulary.** *Built 2026-12-07, `ef5bf2dbf`: field `pattern_use`.*
IF `futon2.aif.pattern-application` already defines the event; HOWEVER it refuses an event unless a recruitment manifest recruited that pattern for a named mission row, and an interactive turn has neither; THEN the Use is written as a field on the turn record with the same four words and the same rejection rule, and conversion to the War Machine event waits for D6; BECAUSE forcing a manifest and row onto every turn would be inventing records to satisfy a schema. The same holds for futon3c's own `record-pattern-outcome!` (MAP surprise 9), which needs evidence ids the reply line does not carry; a `pattern_use` with source `line` is what a later step can promote to either.

**D3. The use parse runs when the turn settles.** *Built 2026-12-07, `ef5bf2dbf`: `futon3c.agency.pattern-use`.*
IF Joe's order of the animals means each presupposes those below; HOWEVER the natural place by his 2026-11-11 ruling is 猴, which is not yet reading turns; THEN the parse runs on the same `:settled` event as 狗's use check, and moves to 猴 when 猴 reads frames; BECAUSE at that event the reply text is on the record. As built it is its own listener and not a part of 狗's hook, so that 狗's off-switch does not also stop it. When no line is given the fallback is `named` (the reply contains the pattern's id); 狗's echo test was not reused, since it is tuned to memory bodies.

Sources a use can have, as built: `line`; `line-other-pattern` (a well-formed line about a different pattern than the one shown; both ids kept); `named`; `no-line` (also given, with a reason, to a rejection that states none); `none-shown` (a pick whose text was not printed); `no-reply`. Checked against the 75 operator records of the last 30 hours without writing: 7 `line`, 21 `named`, 44 `none-shown`, 3 `no-reply`. The 44 and 21 are from before the text and the fixed form were in the header.

**D4. Rejections reach 驴 as text.** *Prompt half built 2026-12-07, `2dea2b272`; store half not built.*
IF a pattern rejected for a kind of situation should rank lower there; HOWEVER 驴's store ranks by nearness to earlier situations and has few positives (it returned no pattern 90 times in 109); THEN uses are written to that store as they are parsed, and the rerank prompt lists the session's last few rejections with their reasons; BECAUSE the store then learns from use on every turn, and the prompt lets 驴 avoid a repeat within the session before the store has enough to rank by.

As built: `lu-rerank/recent-rejections` reads the last eight earlier operator turns of the session and lists the last three fixed-form rejections, with reasons, in 驴's prompt; the ids listed are kept on `lu_ranked` as `rejections_shown`, so a later reading can compare picks made with and without them. Only `rejected` in the fixed form with a reason counts. With no rejections, or with the mode off, the prompt is byte-identical to before (tested). Not yet observed live: no session has a fixed-form rejection in its last eight turns as of this commit.

**D5. A bell gets a pick made from its own text.** *Order: after D1 to D4 hold on operator turns (Joe, 2026-12-07).*
IF bells are 3.7 times operator turns and the pattern in their header was rejected 71 times in 95; HOWEVER that pattern is the receiving seat's last turn-end pick, made for a different task, and a 驴 call per bell is new spend (about $0.40 a day at today's volume); THEN at dispatch the bell's text is searched with the embedding and that pick is shown; 驴 is added for bells only if the embedding's rejection rate stays high; BECAUSE the cheapest change that removes a known 75% miss should be measured before a model call is added.

**D6. What closes a use on an interactive turn.** *Provisional, by claude-4 as the working lead (2026-12-07); reopenable.*
IF Joe's ruling for rows (2026-12-04) is that a use whose row does not close counts against the pattern and "silence counts as nothing"; HOWEVER an interactive turn has no row, and the candidates differ in what they measure (a commit shows work was done, a mission checkbox shows a step was finished, and neither shows the operator found the turn right); THEN the closure of a use on an operator turn is the operator's next turn in the same session, as the Circus already reads it: a turn that takes the work forward closes the use, a turn that redirects or corrects counts against it, and no next turn counts as nothing. The link exists (`prev_operator_turn_id`). Commits made in the turn are kept beside it as a second, weaker signal, not as the closure; BECAUSE the operator's next words are the only one of the three signals that says whether the turn served the operator, and 象 and 馬 already produce a reading of them. Not built: which of 象's reply marks count as taking forward and which as redirecting is to be read off a sample of real turns before it is coded.

**D7. Picking is served from futon3a as five functions, logged per call.**
Search by text; neighbours in the mined graph; a pattern's parts; a pattern's history of picks, verdicts and uses; record a pick. Interactive seats reach them as MCP tools. 驴 is a platform seat and cannot reach a local server, so the whistle code runs the tool loop and calls the same functions directly. The process-pattern boundary from `pattern-mining/README.md` is a parameter of search (`domain`), not a directory convention. The mined graph moves out of `~/notes` into storage that is backed up.

**D8. One toggle.** `M-x pattern-mining-mode` writes or removes one switch file; every piece above checks it. The two existing switch files remain as finer controls.

**D9. The effect test is the pattern-mining README's third candidate.** A helper seat is given a real past decision with a known better outcome, once with the pattern in its header and once without, and the two are scored blind. Tasks come from the three sources in MAP Q12. A pair in which both seats reach the better call is discarded.

**D10. Prediction rides on the call 驴 already makes.** At turn end 驴 is asked for up to three candidates for the next step. On the next turn the comparison with 驴's actual pick is one set membership test. Baselines: 7% by pattern, 14% by family.

### View and interface

- The header block and fixed-form request (exists).
- `M-x pattern-mining-mode` (D8).
- One command that prints the trace for a turn: pick, source, quote, text sha, tool calls, use (C3).
- A weekly report script: use rate and outcome shares by turn origin, rejection rate by source, effect-test results (C6).
- Joe's REPL display shows the same pick as the agent's header. *Open:* the turn-end code path does not have the turn record id.

### Wiring diagram

Required at VERIFY by the lifecycle's test: the deliverable is a loop, more than one party writes fields another reads (header render, agent, post-hook, 驴's store), and records cross a process boundary (JVM to Minus40, JVM to futon3a).

Drawn 2026-12-07 for the part that is built, as a declared ownership map checked by `futon3c.diagramprover.wiring`: [`use-loop-wiring.edn`](../labs/M-pattern-donkey/use-loop-wiring.edn), findings in `use-loop-wiring-findings-20261207.edn` beside it. Seven boxes (turn-service, turn-store, 驴's rerank, the pattern provider, prompt-line, pattern-use, 馬's occurrence check) over ten fields of the turn record.

- The conformance check corrected my first declaration in seven places (for example, `turn-store` and not `turn-service` writes the link to the previous turn; 驴's rerank reads 馬's verdicts). After correction it reports no drift between declaration and source.
- The first run had one structural finding, the expected one: `pattern_use` was written and never read. The prompt half of D4 (`2dea2b272`) made 驴's rerank read it, and the second run (`use-loop-wiring-findings-20261207b.edn`) has no findings of any of the four kinds.
- Not in the map yet: the Minus40 store, futon3a, and the bell path. They are added as D4, D7 and D5 are built.

### Fidelity contract

This mission extends existing behaviour. To preserve, each with a test that already exists or is named:

| Capability | Preserve / adapt | Tripwire |
|---|---|---|
| `Prompt:` line forms read by `turn_frames.py` and `xiang_cascade.py` | preserve | `prompt_line_header_test` asserts the line byte for byte |
| `proposed_patterns` fields 馬 uses to compare sources (`ranked`, `m40_ranked`, `embedding_ranked`, `shown_source`) | preserve; `shown_source` gains the value `驴/previous-round` | `pattern_card_provider_test`, "a previous-round render is recorded with its source" |
| `lu_ranked` shape and 驴's verbatim-quote check | preserve | existing `lu_rerank` tests |
| 狗's `dog_use` | preserve; the use parse is a separate field | to write |
| Render budget (250 ms, no waiting on a model) | preserve | "failed providers never fail or annotate the turn" |
| Claude Platform per-call and monthly limits | preserve | `claude_platform_test`, including the month rollover |

### PSR — Pattern Selection Records

#### PSR-1: `war-machine/ambient-pattern-retrieval` for the use record

- Pattern chosen: war-machine/ambient-pattern-retrieval
- Candidates: war-machine/ambient-pattern-retrieval, peripherals/pattern-becomes-peripheral
- Rationale: its THEN asks for the activation history to be logged as evidence and used to tune
  retrieval. D2 and D4 are that: each use is stored, and the store and the rerank prompt read it.
- Confidence: medium. The pattern speaks of hot and cold zones across the library, which
  this design does not yet compute.

#### PSR-2: `pattern-mining/probe-the-claimed-property-not-the-acceptance-proxy` for the effect test

- Pattern chosen: pattern-mining/probe-the-claimed-property-not-the-acceptance-proxy
- Candidates: the same; none other read
- Rationale: the claimed property is that behaviour improves. The use line is a proxy for it.
  D9 probes the property directly, with a failing baseline required.
- Confidence: high for the choice; the test itself may come out null.

### The hole this mission fills (stated at DERIVE exit)

`futon-theory/derive-exits-on-a-minted-sorry` asks that DERIVE end on an explicit have → want arrow, so that ARGUE has a stated target.

- **Have:** a pattern is retrieved on every operator turn and, since 2026-12-07, its text is in the header, the agent's answer is stored, and 驴 is told of recent rejections. None of this has been shown to change what an agent does.
- **Want:** a measured difference in agent behaviour that is attributable to the pattern shown, and a picking process whose misses are recorded and reduce over time.
- **Gap kind:** evidence, not mechanism. The mechanism for operator turns exists; what is absent is the test (D9) and the readings over time (C6).

The arrow is written here and not in the arrow store. The mint is `meme.identity/mint-or-unify!` in futon3a (found after Joe's pointer, MAP surprise 11); it has not been run for this mission, since the store was last written in June and its endpoints must name existing nodes.

**DERIVE exit: Met.** (Joe, 2026-12-07: "the continuity between one turn and another is a reasonable thing to maintain, it's not fully self-contained for 驴 but that's OK", which accepts D6's basis, and "the next step here is not building but ARGUE".)

## ARGUE

Written 2026-12-07 by claude-4 at Joe's request: "ARGUE to prove that the solution you derived is inevitable". The method is elimination: for each decision, the constraints that bear on it and the alternatives they rule out. Where a decision is not forced, that is said. Three decisions are revised by what the survey found.

### The constraints

Each is from Joe's words in HEAD, from a ruling, or from a MAP measurement.

- **K1. Reading must be shown, not assumed.** The occasion was a pattern in the header that was not read (pilot row 1).
- **K2. The agent "should fix the retrieval method or the pattern"** when a pattern is irrelevant (Joe, HEAD).
- **K3. Picking must be "traceable and improveable"** (Joe, HEAD).
- **K4. Usefulness is the claim to be tested**, not delivery or reported use (Joe: "haven't managed to show that they are useful").
- **K5. Order of work: interactive turns first**, unattended later; a cascade earns unattended use by its interactive record (Joe, 2026-12-07).
- **K6. Cost per turn is small**: the header render has 250 ms and may not wait on a model; 驴 already makes one call per operator turn.
- **K7. The operator decides whether it runs** (Joe: "a toggle, so that I could decide").
- **K8. Existing readers must keep working** (the fidelity contract).
- **K9. Do not build beside what exists** (`war-room/wr-4-inhabit-before-building`).

### The argument, decision by decision

| Decision | Forced by | Alternatives ruled out | Grade |
|---|---|---|---|
| Pattern text in the header (I1) | K1, K6 | A name alone: was not read. A tool the agent may call: reading becomes optional again. | Forced |
| D1 fixed-form line from the agent | K1, K6 | A second model judging use: a call per turn, and it cannot know whether the pattern changed what the agent did. Free text: seven forms in one day, unparseable. 狗's echo test alone: detects mention, not use. | Forced |
| D2 use stored on the turn record in the four existing words | K3, K8, K9 | A new vocabulary: two already exist with these words. The War Machine event or `record-pattern-outcome!` directly: both refuse a record without ids an interactive turn does not have. | Forced, given those two schemas stay as they are |
| D3 parse at settle | K6 | At render: the reply does not exist yet. In 狗's hook: 狗's off-switch would stop it. | Forced as to when; the namespace is a choice |
| D4 rejections to 驴 as text in its prompt | K2, K6 | Agents editing the retriever on a miss: many seats, one retriever, conflicts on single cases (tension 3). Retraining the embedding: slow, and 驴 is already the better picker. | Forced for the prompt half. The store half is *not* forced: see R1 |
| D5 bells get their own pick, later | K5, MAP surprise 3 | Leaving the stale pick: 75% rejected. 驴 per bell at once: new spend before the cheap fix is measured. | Order forced by K5; the embedding-first choice is a judgement |
| D6 the operator's next turn closes a use | K4, Joe 2026-12-04 "silence counts as nothing" | A commit: shows work, not that it served. A checkbox: most turns tick none. | Accepted by Joe as reasonable; not the only possible reading |
| D7 picking served from futon3a, logged | K3 | — | **Not forced.** K3 needs a log of what the picker saw and chose. `lu_ranked` already records pool size, picks and quotes. Under K9 the five functions are justified only if a logged pool on the turn record proves insufficient. Revised: see R4 |
| D8 one toggle | K7 | Two existing switch files: the operator would have to know both. | Forced; amended by R3 |
| D9 the paired effect test | K4 | Use-line rates: a proxy (PSR-2). Before-and-after comparison of sessions: no control. | Forced that there be a paired test with a failing baseline. The task sources are a choice |
| D10 prediction on 驴's existing call | Joe's interest; K6 | A separate predictor: a new call per turn. | **Not forced.** It is an experiment with a stated kill threshold (C8), and nothing else depends on it |

So the operator-turn loop (text, line, record, rejections to the prompt, toggle) is forced by the constraints, and the effect test is forced in kind. Three things are not: the futon3a service, the store half of D4, and prediction.

### Revisions the survey makes to DERIVE

- **R1. A rejection is classified before it is fed anywhere** (`workshop/revise-patterns-from-observed-use`). That pattern's THEN: record the pattern version, then "classify the finding before proposing a response: application error, scope mismatch, ineffective advice, rule conflict, apparatus fault, or insufficient evidence". As built, every rejection goes to 驴 as if it were a retrieval miss. The pilot log already separates three kinds by hand (the pick, the pattern's text, the header). Of the five rejections on 12-07, four were scope mismatches and belong with 驴; the 14th row (a pattern describing a superseded state machine) was a fault in the pattern's text and should go to the pattern's owner, not lower its rank. Revision: the use line's reason is classified, by the agent in a word or by 馬, and only scope mismatches reach 驴. The pattern version it asks for is I5, already built.
- **R2. The loop needs its gain measured from the start** (`war-room/wr-27-a-loop-is-born-instrumented-for-its-gain`): "the fraction of returned signals that change subsequent acquisition or action". The rejections were wired into 驴's prompt with the ids recorded (`rejections_shown`) but with no reading of whether they changed a pick. Revision: the weekly report (C6) includes, of the picks made with rejections listed, the share where a listed pattern was in the candidate pool and was not picked, against the same share for picks made without. Without this the feedback criterion C4 could be met by a constructed case while the live loop does nothing.
- **R3. The off switch states what turns it back on** (`war-room/wr-26`): the toggle writes a countable re-arm condition into the switch file, not only in this document.
- **R5. A Use names its Want** (claude-27, from the War Machine's code; see Theoretical coherence). Open: how a turn names its want. A session's mission clock is one source but is unreliable as it stands: this session is clocked to E-interpret-at-the-click while working on this mission. When the session is not working a mission row there is no name at all, and that is undecided on the War Machine side too.
- **R6. The store half of D4 goes to the pattern posteriors, not to a new record kind in Minus40** (MAP surprise 11). M-pattern-posteriors already defines what a use does to a pattern's standing: α for a use the work rested on, β for one that failed, a bounded multiplier at pick time, and the rule that a pattern with no record is neutral. What it lacked was a live source of both successes and failures. `pattern_use` with its closure observation is such a source: applied or adapted with the use closed counts toward α, applied or adapted with the next turn redirecting counts toward β, and a rejection for scope mismatch (R1) is not evidence about the pattern at all, only about the pick. This replaces "uses are written to 驴's store" in D4. Whether 驴's rerank then reads the multiplier, or only the embedding pool is reordered by it, is not decided.
- **R5, continued: the want is an arrow endpoint.** The futon3a arrow store answers most of "how a turn names its want". A want is a named endpoint; an arrow from what the session has to what it wants is found again by that pair, so two turns an hour apart that work toward the same want land on the same arrow without either knowing the other's record id. For a mission, the mission's own have → want statement (the DERIVE exit above) is the arrow, and its checkbox rows are finer wants under it. What remains open is who names the endpoint for a turn: the agent in its reply (a second fixed-form line), 象 in its reading of the operator turn, or the session's mission clock.
- **R7. Stitching patterns across turns reads 馬's existing verdicts** (Joe, 2026-12-08: "what about using 象 or 馬 to stitch together patterns? … I don't know if anyone is doing the offset analysis that shows how one turn relates to the next"). What exists: for each proposed pattern 馬 maps its four parts (IF, HOWEVER, BECAUSE, THEN) twice, once on the turn alone and once on a chain window of up to four operator turns, each map naming the turn its quote is in (`ma_occurrence.clj`, field `pattern_verdicts`, sub-maps `turn` and `chain`); `ma-strand` publishes each pattern's cross-turn quotations as graph edges. In the seven days to 2026-12-08, 151 of 345 mapped patterns have parts lying in more than one turn. What nobody does: join one pattern to another. A first join needs no model: pattern P meets pattern Q where the words 馬 quoted as P's THEN overlap the words it quoted as Q's IF or HOWEVER, in the same turn. Run once over those seven days (898 non-void chain maps, six sessions): 26 such joins, 14 of them with Q read on a later turn than P. This is the join Joe's ruling describes (squares meet at corners), and it gives the Cascade entity edges between patterns without a clocked mission. It is sparse, and it depends on 馬 having been shown both patterns; whether to ask 馬 for the join directly is open. With R5 this replaces "which earlier pattern's THEN the current one took up" being recorded by the agent.
- **R7, continued: the offset between 馬's verdict and the agent's use** (frame 24 of this session, 2026-12-08). The pattern shown on frame 24 was `devmap-coherence/ifr-f3a-piti-audit`. The agent rejected it for that turn; 馬 read it as partial, with every mapped part quoted from frame 23's reply. Both are right about different rounds: the pick is made for the previous round, 馬's chain window lets it be found there, and the agent answers for the round it is in. Over all 28 turns that have a fixed-form answer and a verdict for the same pattern: of the 24 where 馬 found the pattern (occurrence or partial), the mapped parts lie only in earlier turns in 17, only in the turn itself in 3, and in both in 4. Of the 7 rejections, 馬 found the pattern in 4. So 馬's verdict on the shown pattern is mostly a reading of the round that produced the pick, and the agent's line is a reading of the round after. A pattern that 馬 finds in round n and the agent uses in round n+1 has carried over; one 馬 finds in round n and the agent rejects in n+1 was right for the last round and not for this one. That pairing is the turn-to-turn relation Joe asked about, and both halves are already on the record.
- **R8. The cascade is a belief about which problem is being solved, updated each turn** (Joe, 2026-12-08: "the cascade could be a Bayesian updating model, i.e., 'what problem are we solving' remains an open question until such time as it is fully specified or solved"). This replaces R5's question of who names a turn's want: nobody names it; it is inferred, and held open. Hypotheses are problems; each turn's evidence is the patterns 馬 found (occurrence, partial) and the agent's answer (applied, adapted, rejected); a pattern bears on a problem through the library's `@why` edges, which exist for this purpose (582 patterns carry one; 400 edges point at 49 of the 61 `problems/` nodes). The futon3a arrow statuses are the stages of such a belief: observed together, want committed, method constructed.
  - **First run** (`../labs/M-pattern-donkey/problem_posterior.py`, a sketch: uniform prior over the 61 problem nodes plus "none of these", likelihood ratio 3 per unit of evidence along a `@why` path of at most two steps, no forgetting). On this session's 25 operator turns the belief stays flat for nine turns and then concentrates, reaching 0.98 by turn 23.
  - **It concentrates on the wrong problem**: `problems/devmap-self-consistency-standards`, carried there by the `devmap-coherence/ifr-*` patterns from the excursion on the seven factors and the futon3a audit pattern. Three reasons, each a design requirement: (a) the problem this session is actually about (retrieved patterns are not shown to be useful) has no node in the library, and "none of these" can never gain belief under this likelihood, so the model must be able to say that no known problem fits and to mint one; (b) only 29 of 91 evidence items had any path to a problem, so one well-linked family dominates; (c) evidence never decays, so an excursion ten turns ago outweighs the current thread.
  - **What it settles:** the mechanics are cheap and need no model call. What it leaves open is the hypothesis space: library problems, mission rows, and problems minted in the session, and how a belief that no known problem fits is represented.
- **R9. The cascade is grown from the session's patterns by attachment on shared words; the problem is its narration** (Joe, 2026-12-08: the `problems/*` namespace "doesn't specify problems but is a meta-layer to specifying problems"; "what we'd want for building a 'cascade' would be some kind of preferential attachment model for building a semilattice from those patterns"; "'what problem is being solved' … is actually a narrativisation of the cascade, but we'd need to have the cascade matched to the actual words/intents from our turns, i.e. the 'double square' structure"). This supersedes R8's hypothesis space: the problem is not picked from a list but read off the structure.
  - **Demo** (`../labs/M-pattern-donkey/session_cascade.py`; output for this session in `demo-session-cascade-b3a54669.md` and `.svg` beside it). Each pattern 馬 found is a double square: the pattern's four parts beside the situation element, verbatim quote, speaker and frame 馬 matched to each. Patterns enter in the order first read; a new one attaches to at most two earlier ones by overlap × (1 + degree); overlap is a shared run of four words between quotes in the same turn, weighted 2 when the earlier pattern's THEN meets the later one's input (a corner) and 1 when two inputs share words (common ground). No model call.
  - **Result on this session** (26 operator turns): 47 patterns found by 馬; 13 attach, by 9 edges (1 corner, 8 ground), in five pieces; 2 patterns have two parents; every pair with a common ancestor has a single greatest one. 34 patterns attach to nothing.
  - **What it shows.** The largest piece is the DERIVE go-ahead: `iching/hexagram-64-weiji` and `hexagram-49-ge` share Joe's "MAP is likely done enough that we could start to DERIVE"; `operator/say-a-continue-means-follow-the-path` joins both; `task-selection/the-operator-asked` attaches at a corner, its IF being the words that were hexagram 49's THEN ("OK if DERIVE has more work to do…"). Read in order that is a narration: a judgement that the map suffices, a go-ahead, the go-ahead taken as a warrant, the ask treated as the check.
  - **Limits.** Nearly all edges are common ground (several patterns reading one sentence of the operator's), so the structure is mostly wide, not deep; a link exists only where 馬 happened to quote overlapping words, so two patterns about one topic in successive turns with different quotes do not meet; with so few edges the degree term has decided nothing yet. The semilattice check passes on a structure too small to fail it.
- **R10. The narrative layer starts from the text** (Joe, 2026-12-08: "what is most missing I think is the narrative layer which would take the cascade and convert it into something we can discuss or interrogate textually … the 'double square' that matches actual text to the patterns is crucial … We could look at that on even just a couple of frames to pilot").
  - **Pilot** on frames 18 and 19 of this session (`../labs/M-pattern-donkey/frame_narrative.py`; output `demo-frame-narrative-b3a54669-18-19.md`). For each frame it prints the words said, by Joe and then by the agent, and under each quoted span the pattern parts 馬 read it as, with the pattern's own text and 馬's statement of the situation; then the parts that found no words, with 馬's reason; then the agent's answer to the pattern shown; then any corner. Nothing is composed: every line is a field of the turn records.
  - **What the pilot shows.** One sentence of Joe's on frame 18 ("MAP is likely done enough that we could start to DERIVE") carries three readings: the IF of `iching/hexagram-64-weiji`, the BECAUSE of `hexagram-49-ge`, and the IF of `operator/say-a-continue-means-follow-the-path`, the last two read back from frame 19. Frame 19's single sentence is the IF and the THEN of `operator/grant-the-go-ahead`, the IF of `say-a-continue…`, and the IF of `task-selection/the-operator-asked`. So the text side shows where readings pile up on the same words, which the pattern side alone does not.
  - **What it lets one ask of a frame:** which words made a pattern apply; which of its parts found nothing (for `hexagram-49-ge` the IF and HOWEVER, which is what the agent's own answer said: "the premise … did not apply"); which readings were made only in retrospect.
  - **Defects seen.** For the two hexagram patterns 馬's statement of the situation repeats the pattern's text instead of describing the turn, so the right-hand square is empty in substance. Most readings of a frame arrive one frame late ("read back from frame 19"), because the patterns proposed for a frame are picked from the round before. The output is a listing, not prose: turning it into a paragraph that can be discussed is the step that would need a model, with each sentence required to carry its quote.
- **R11. A reader seat narrates from the listing; and where this meets the War Machine** (Joe, 2026-12-08: "the War Machine could in principle select E-interpret-at-the-click … or M-pattern-donkey … and it would *have to* create a cascade that would walk through the problem. Here we have a lot more to go on … I am hoping that these methods can converge so that if we're able to build cascades from the logged turns, we could do it non-interactively on demand later").
  - **Narration trial.** 馬-sonnet was given R10's listing for frames 18 and 19 with five rules (each claim carries five consecutive quoted words; name a pattern only where matched; say what found no words; add nothing; end with the problem in one sentence). Result in `../labs/M-pattern-donkey/demo-frame-narration-b3a54669-18-19.md` (219 words, one call). Checked by string match: 8 of 10 sentences carry a valid quote; one quotes four words ("go ahead and continue"), verbatim but short of the rule; one is the sentence about parts that found no words, which cannot quote and should be exempt. All seven patterns it names are in the listing, each with the part the listing gave. Its last sentence: "The problem being worked on: deciding how DERIVE could proceed from a mapped mission with an open decision, D6, under an operator's go-ahead, while recording pattern use on the turn record."
  - **What it lost.** The readings made in retrospect (frame 18's sentence as the BECAUSE of `hexagram-49-ge` and the IF of `say-a-continue…`) are not in the narration, so the piling of readings on one sentence, which was the listing's main finding, is gone. A narration rule should require them.
  - **Where the two methods meet.** The War Machine builds a cascade for a mission from a recruitment record: for each open row, the patterns a reader judged to bear on it, each with `:pattern :relation :judgement :because :why :test` (claude-27's note). A logged session already holds, per pattern, 馬's judgement (occurrence or partial), the words it rests on (a `:because` that is a verbatim quote), and the agent's answer. What it lacks is the row. So the converging step is one function: from a session's double squares and a mission's rows, emit a record in the War Machine's recruitment shape, after which its own `want_cascade` code builds the cascade with no change. Run on demand over a past session, that is the non-interactive construction Joe describes, and it can be compared with the cascade the War Machine's own reader recruits for the same mission from the mission text alone.
  - **Not attempted, and why.** Assigning patterns to rows by word overlap with this mission file would be circular here, since the file quotes the session's turns. The test needs a mission whose text was written before the session, or the War Machine's reader doing the assignment.
- **R12. The session's turns and the mission's rows are matched; the narration then names the mission's problem** (Joe, 2026-12-08: "that narration remains kind of abstract b/c it doesn't specifically zero in on the actual problem to be solved in M-pattern-donkey … I don't agree that 'matching would be circular' that isn't how circles work. We have 2 existing sources of data describing the same thing. See if you can match them."). R11's "not attempted" is withdrawn: two records of the same work are there to be matched, and that the mission file quotes the turns makes the match easier, not invalid.
  - **Match** (`../labs/M-pattern-donkey/match_rows.py`; output `demo-row-match-b3a54669.md`, and the same as data in `demo-row-match-b3a54669.json` in a recruitment-like shape: row, sentences said, patterns with their verbatim `because`). Words only, TF-IDF cosine, no model. Each frame goes to its nearest row; each pattern 馬 found goes to its nearest row above a floor of 0.06.
  - **Result** (29 frames, 49 patterns, the 10 rows C1 to C9 and C1b): 16 frames land on a row and 13 on none; 23 patterns are placed and 26 are not. The frame matches recover where rows came from: C7 (toggle) from Joe at frame 9, "Maybe there could be a M-x pattern-mining mode that we turn on and off with a toggle"; C8 (prediction) from frame 12, "next pattern prediction"; C9 (hand-over) from frame 14, "the full-on automation of the War Machine being scaffolded by cascades that have proven themselves in interactive sessions"; C5 (effect) from the agent at frame 13. C1, C3 get no frame. The pattern placements are weaker: cosines of 0.06 to 0.27, several resting on one shared word.
  - **Walk** (`demo-mission-walk-b3a54669.md`, 馬-sonnet, one call, 401 words): given the mission's one line and the row-by-row match, with the quote rule and an instruction to say when a placement looks accidental. Every quotation in it is verbatim from the listing (checked by string match). It calls one placement an accident of shared words (`coordination/capability-gate` on C5, whose words are "Which seats are on Fable") and says C1, C1b and C3 were not reached. Its last sentence: "The problem: nothing yet shows whether the agent reads the pattern in its header, whether use is recorded, whether that record changes later picks, or whether any of it makes a seat succeed where it otherwise fails." That is the mission's problem as IDENTIFY states it, reached from the logged turns and the rows.
  - **Limits.** One row per frame, so a turn that touched several rows (frame 13, which wrote them all) is credited to one. The rows are completion criteria; most of the session's turns worked on design decisions, which are not rows, hence 13 frames on none. The walk reports the state as of the rows' wording ("nothing yet shows"), not what has since been built.
- **R13. Blind reconstruction of another session** (Joe, 2026-12-08: claude-27's session, "quite stupidly clocked in on E-kimi-task-539 … it would be interesting to see if you could reconstruct what that session is about"). Session `454d529f`: 334 operator frames, 2026-11-29 to 12-08. The matcher is never given the clock or told what the session is.
  - **By checkbox rows** (`which_mission.py`, 361 files, 2,813 rows): diffuse. The top file gets 38 of 325 votes; long generic rows attract frames, and the excursions claude-27 actually drives have too few checkbox rows to be candidates. Not usable as it stands.
  - **By whole documents** (`which_mission_docs.py`, 759 M-/E- documents, each frame with two neighbours either side): a coherent timeline. Frames 105 to 204 (12-01 to 12-04) go to `E-interpret-at-the-click` almost without exception; from frame 244 (12-04) the nearest document becomes `E-final-plop-before-next-click`. Independent check, not used by the matcher: the first file was created 2026-12-02 and the second 2026-12-04, both naming claude-27 as driver, the second naming the first as parent.
  - **Against the clock on the records.** 127 frames carry a clock, across twelve missions (M-wm-wiring ×30, M-typed-memories ×25, M-cascade-live-causal ×21, …). The matcher's nearest document is the clocked one in 6 of 127 frames (4%) and its majority agrees with the clock in 1 of 16 clocked segments. Read against Joe's words, the clock is what is wrong: frame 148, clocked M-typed-memories, is "'recruit by want' sounds a bit similar to the 'magnet' that I'd proposed…", which is E-interpret-at-the-click's subject. 207 of 334 frames carry no clock at all. So the clock cannot name a turn's want (R5), and cannot serve as ground truth for this either.
  - **The story** (`session_story.py` makes the listing: 29 segments, each with Joe's sentences nearest the matched document; `demo-session-story-454d529f.md` is 馬-sonnet's narration from it, one call, 532 words). 34 quotations, all verbatim from the listing (two differ only in the style of an inner quotation mark). It follows the session from usage and dispatch, through the cascade-live page ("a dumpster fire of red boxes", "we should focus on the 21 or so War Machine gaps"), to E-interpret-at-the-click, to "Let's save your whole plan in E-final-plop-before-next-click", "the Clojure is aligned with the Lean", "I have totted up 174 gaps" and "there is really no point running a click until all of these items are finished". Its conclusion: "closing the gaps in the cascade-live page and the War Machine's Lean and Clojure specification, with benefits and interpretation-at-the-click as recurring threads", and under "Unsure" it says it cannot tell what the "click" runs.
  - **Limits.** Both documents were written during the session and carry its vocabulary, which is why they match; a session with no document written from it would match only loosely. Only Joe's turns are read: the unattended runner turns Joe mentions are not operator records and are absent. The patterns and double squares were not used at all in this reconstruction; documents and Joe's sentences were enough to say what the session is about, and the cascade would be needed to say how the work moved.
- **R4. D7 is reduced.** First add the candidate pool (ids) to `lu_ranked`, which makes a pick traceable on the record at no new service. The futon3a functions are built only for a use the record cannot serve: an interactive agent asking for a better pattern mid-turn, which is K2's "fix the retrieval method" done by the agent itself.

### Pattern cross-reference

| Pattern | Where it applies | How |
|---|---|---|
| war-machine/ambient-pattern-retrieval | D2, D4 | Activation history logged and read by the picker (PSR-1) |
| peripherals/pattern-becomes-peripheral | I1 | The pattern sits in the header, where the work starts |
| pattern-mining/probe-the-claimed-property-not-the-acceptance-proxy | D9 | The use line is the proxy; the paired test probes the property (PSR-2) |
| workshop/revise-patterns-from-observed-use | D4, I5 | Revises D4 (R1) |
| measurement/ghost-as-typed-sorry | I3 | Absence of a use line is a typed source; already built that way |
| peripherals/read-existing-seam-before-implementing | D2, D3, D7 | Supports reusing the settle event and the turn record; counts against D7 as first drawn (R4). The unused `record-pattern-outcome!` was found only in DERIVE, which is this pattern not followed in MAP |
| cascade-construction/run-it-on-a-real-case | D9 | Tasks are real recorded decisions, not constructed ones |
| workshop/distinguishing-cases-before-adoption | D9 | Asks for "a nearby contrasting case where that response should not be required": the discarded both-pass pairs are that case, and should be kept and reported, not thrown away |
| futon-theory/derive-exits-on-a-minted-sorry | DERIVE exit | The have → want statement above |
| snatch/widen-the-cascade-only-on-evidence | Cascade entity, C9 | Its THEN: admit patterns one at a time, "ordered by what the previous admission bought", and stop on a rule stated in advance. For a cascade derived from uses this gives the admission rule: a pattern joins a want's cascade only on a use that was applied or adapted and whose closure was observed; shown, rejected and obvious uses admit nothing |
| problems/undeclared-cascades-cannot-be-audited | Cascade entity | The problem this entity answers: structure held only in an agent's judgement on a turn "teaches the store nothing" |
| cascade-live/unattended-work-waits-at-a-named-point | D5, C9 | Read in pilot row 13; bears on what an unattended turn does when no pattern fits. Not yet used in the design |
| coordination/pattern-search-protocol, musn/pattern-action-rpc | D7 | Earlier designs for logging candidates and actions by RPC. Neither has a live writer; they are precedent for R4's caution, not support for D7 |

Searched with ten queries over the embedding index through the running JVM; the patterns above are those whose IF and THEN I read and found to bear on a decision. Read and set aside: `control/agential-pattern-hygiene` (about maintaining a pattern's evidence sections), `aif/permission-to-revise-the-prediction-after-acting`, `features/operator-turns-enter-the-observation-vector`.

### Theoretical coherence

The anchoring in IDENTIFY holds for four of its six items and has shifted for one.

- Ambient retrieval, pattern-as-peripheral, probe-the-property and E-prove-memory-useful (delivery, effect, absence) each map to a built piece or a planned test, as the table shows.
- **Shifted:** active inference. IDENTIFY anchored it in prediction (D10). Joe's later remark, that 驴 "flips" from pattern retrieval into a predictive-processing machine, puts the prediction error at the centre and not at the edge. In the design as argued, the use line is already an error signal on the pick (the pick predicted the pattern would fit; the line says whether it did), and D10 adds a second one on the next step. The design serves the theory only if those errors change the picker, which is what R2 measures.
- **Not served yet, now with a stated remedy:** `forward-model/the-forward-model-is-a-pattern-cascade`. As derived, picks are single patterns per turn and the design had no entity for a cascade, though C9 names one. claude-27 answered from the War Machine's code (2026-12-07; full note `futon2/holes/labs/wm-contract/NOTE-interactive-cascade-history.md`, futon2 `1c2e0dd2b`; read on branch `claude32/pc-r2-runner`, not yet on main):
  - **What a cascade is there.** It is computed on each click, neither stored nor authored. A reader seat recruits patterns for open checkbox rows of a mission; rows and patterns are vertices, recruitments are edges, and a cascade is one connected piece (`want_cascade.clj`, fields `:id :wants :nodes :joins`). Patterns meet at a row both serve; rows meet at a pattern recruited for both.
  - **Why a chain of picks is not one.** Turn adjacency does not say what a pattern was for. Two consecutive picks may concern unrelated things, and two an hour apart may serve the same hole.
  - **The one field to add:** the want the turn was working on, under a stable name. With it, applied and adapted uses form the same want and pattern graph, and its connected pieces are cascades with nothing further recorded. Which earlier pattern's THEN a turn took up is left for later; the War Machine does not consume it.
  - **This revises the design (R5):** a Use names its Want. Entities Want and Cascade are added to DERIVE's table.

### What C9 can and cannot claim (from the same answer)

- **There is no entry point.** Nothing in the War Machine reads an offered cascade. The three records a history could land in are test records (no production store exists), application events (nothing writes them), and `used-toward` (the promotion bar Joe ruled on 2026-12-04: recruited, applied or adapted, and a closure observation).
- **A pick is not a recruitment.** An application event is refused unless a recruitment manifest recruited that pattern for that row. 驴's pick would not pass. Either 驴's pick is recorded as a recruitment of another kind or the requirement is loosened for interactive use. Undecided on both sides.
- **"Applied" is not "stood".** The War Machine's score reads stood and refuted counts, not use. In its test pilot a reader asked for the outcome in one word chose "refuted" 48 times in 49 when the remedy was simply not built; the fix was two separate observations with the outcome derived. For this mission: "effective" needs an observation made after the turn and apart from the use word. That is what D6 already is (the operator's next turn), so D6 is supported by this finding and not only by convenience.
- **Nothing shows causation.** `pattern_application` describes itself as non-causal evidence. D9's paired test remains the only part of this design that could show a pattern changed an outcome.
- **So C9 is restated:** this mission's side of the hand-over is a set of Uses that name their Want, each with a separate closure observation, from which cascades can be derived. Reading them into a click is War Machine work that does not exist yet, and is not this mission's to build.

### Rationale citation

- `@why war-room/wr-27-a-loop-is-born-instrumented-for-its-gain` for the loop as a whole, with R2 as the instrument it requires.
- `@why war-room/wr-4-inhabit-before-building` for reusing the header, the turn record and the settle event, and for R4.
- `@why war-room/wr-26-a-capability-switched-off-carries-its-re-arm-condition-in-writing-at-the-switch` for D8 as amended.
- `war-room/wr-2-pattern-library-stays-canonical` bears on the header's last sentence ("If the pattern's text is wrong, edit the file"): edits go to the futon3 library and nowhere else. Nothing in the design copies pattern text.

### Trade-offs

- **The agent grades itself.** The use line is the agent's own report, and an agent can write "applied" to anything. Accepted because no other party knows, and because the claim of usefulness does not rest on the line: it rests on D9.
- **驴 picks from the previous round.** The pattern shown answers the completed exchange, not the words just typed. Joe accepts this continuity. The cost is that a change of subject gets a pattern for the old subject for one turn.
- **Bells wait.** The turns where agents behaved worst are served last. Accepted on Joe's order of work; the measured 75% miss rate on bells stands until then.
- **About 150 to 300 words of header on every turn**, read whether or not the pattern fits.
- **One more record field** (`pattern_use`) beside two unused outcome schemas, rather than satisfying either.

### Generalization

The same loop (show the text, ask for a fixed-form answer, store it, feed rejections to the picker, test the effect in pairs) applies to memories, which is E-prove-memory-useful's subject: 狗's recall is shown in the same header and has a use check but no request to the agent and no rejection path. To apply it there, the header would ask for a line about the memory shown, and the reasons would go to 狗's recall. For the War Machine the four words are already shared; what would change is D6, since a click has a mission row to close and a turn has only the operator's next words.

### Plain-language argument

We keep a library of advice, and on every turn the system picks one piece of it for the agent. Until today the agent was shown only the title and usually ignored it. Now the agent is shown the advice itself and must say in one line whether it used it, and if not, why not; that answer is kept, and the picker is told about recent refusals so it can choose better. Whether any of this makes the agents work better is not yet known, and the only way to find out is to give the same real task to two agents, one with the advice and one without, and see whether the first does better. Everything else in the plan is either needed to run that comparison honestly or is marked as optional.

**ARGUE exit: closed by returning to DERIVE.** (Joe, 2026-12-08: "we have done ARGUE and that led to some new ideas for DERIVE, and we have also done a bit of piloting which should further inform DERIVE, so we need to go back to DERIVE to firm up what the actual design is that we are going to implement".) ARGUE did not show the first design inevitable; it showed which parts were forced and produced revisions R1 to R13. The lifecycle allows the return.

## DERIVE, second pass

Written 2026-12-08 by claude-4. This section is the design to implement. Where it differs from the first DERIVE section above, this one holds. It folds in R1 to R13; each item says which.

### What is being built, in one paragraph

On every turn Joe takes part in, the agent is shown one pattern with its text and answers for it in one line; the answer is stored and tallied, and the picker is told of recent misfits. From the same records a model of the session is grown: a graph of the patterns found in it, each tied to the words it was found in, and a narrative of that graph which is revised as the session goes on. The model is what lets anyone ask what design a session is making. Whether patterns change what agents do is still settled only by a paired test.

### What is already built and stays

| Piece | Where | Since |
|---|---|---|
| Pattern text in the header, with the fixed-form request | `transport/http.clj` | 12-07 |
| 驴's pick for the previous round shown at once | `agency/pattern_card_provider.clj` | 12-07 |
| Sha of the text shown, on the pick | `agency/prompt_line.clj` | 12-07 |
| Use record parsed at settle (`pattern_use`) | `agency/pattern_use.clj` | 12-07 |
| Recent misfits listed in 驴's rerank prompt | `xiang/lu_rerank.clj` | 12-07 |
| Per-pattern tally (used, misfit, obvious) | `agency/pattern_tally.clj` (kimi-6) | 12-08 |
| Wiring map of the use loop, checked clean | `holes/labs/M-pattern-donkey/use-loop-wiring.edn` | 12-07 |

Sketches in `holes/labs/M-pattern-donkey/` that the design below turns into code: `session_cascade.py`, `frame_narrative.py`, `match_rows.py`, `which_mission_docs.py`, `session_story.py`.

### What is dropped

- **A pattern on turns without an operator side** (first pass D5; Joe 2026-12-08). Removed, not improved: see E1.
- **futon3a as a picking service and its arrow store** (D7, R4, R5, R6). Nothing in the piloting needed them. From futon3a only one rule is kept, in E3.
- **Uses written to 驴's Minus40 store** (D4's store half). Replaced by the tally.
- **A belief over the library's `problems/` nodes** (R8). Joe: that namespace is a layer for specifying problems, not a list of them. The first run converged on the wrong one.
- **The mission clock as the name of what a turn works toward** (R5 as first answered). Wrong in 15 of 16 clocked stretches of claude-27's session (R13).
- **Matching frames to checkbox rows across all missions** (R13, first attempt). Diffuse.

### Entities

| Entity | What it is | State |
|---|---|---|
| **Frame** | One operator turn and its reply. The only unit that gets a pattern, a use, or a place in the model | exists (turn record, origin `operator`) |
| **Pick, Shown text, Use** | As in the first pass | built |
| **Double square** | 馬's reading of one pattern on a frame: for each of IF, HOWEVER, BECAUSE, THEN, the situation element, the verbatim quote, who said it and in which frame; or the reason no words were found. Carries the pattern file's sha256. Complete (all four parts) in 22% of cases; only those could become a War Machine square | exists (`pattern_verdicts`) |
| **Carry** | For a pattern shown on frame n+1: 馬's verdict on it over the earlier round, paired with the agent's use on n+1. Values: carried (found, then applied or adapted), lapsed (found, then rejected), cold (not found, rejected), taken up (not found, yet applied or adapted) | new; derived, no model call (R7) |
| **Tally** | Per pattern: used, misfit, obvious, and now the four carry counts | built; carry counts to add |
| **Session graph** | Per session: nodes are patterns 馬 found, each with its double square; edges join patterns whose quoted words overlap, as a corner (one's THEN is another's input) or as common ground. Grown one frame at a time, never rebuilt from the end | new (R9); sketch exists |
| **Narrative** | Per session: a text written by a reader seat from the graph's listing, every claim carrying quoted words; each revision is given the previous one and says what changed | new (R10 to R12); two trials |
| **Work reading** | Per stretch of frames: the mission or excursion documents nearest the frames' words | new (R13); sketch exists |
| **Prediction** | Per frame: up to three patterns expected next | new; experiment |

### Decisions

**E1. Only frames get a pattern.** *(Reverses D5.)*
IF bells, park wakes and nudges carry the seat's stale pick and agents reject it three times in four; HOWEVER the first pass meant to fix that by picking from the bell's own text; THEN the header carries a pattern block only when the turn has an operator side, and nothing is retrieved, stored or tallied for the rest; BECAUSE a pattern models an exchange between Joe and an agent, and a turn with no operator voice has no exchange to model (Joe, 2026-12-08). This also closes the open pilot defect "a park wake carries an unrelated pick" (rows 5 to 7, 20, 21, 25, 26) by removal.

**E2. The per-frame loop stays as built.** Pick from the previous round, text shown, one-line answer, use stored, recent misfits to 驴. Two additions, both small:
- *The answer's reason is sorted before it counts against anything* (R1). A misfit is a scope mismatch by default and goes to 驴. When the agent's reason says the pattern's own text is wrong or out of date, it goes to the pattern (a flag in the tally) and does not lower the pattern's standing as a pick. The agent marks this by writing `rejected (text)` in place of `rejected`; no second reader is used. **Built 2026-12-11:** `pattern-use` records `:rejection_kind "text"`, the tally counts it as `:text-fault` rather than `:misfit`, and the header states the form. 驴 excludes text faults from its recent scope-misfit feedback whether the use has already been settled or is parsed on demand. The interactive turn's Pattern-use line is the evaluation record; PSR/PUR remain available for noninteractive work without a shared completion gate.
- *The loop reports its gain* (R2, `war-room/wr-27`). The weekly report gives, for picks made with misfits listed, how often a listed pattern was in 驴's candidate pool and not picked, against the same for picks made with none listed. For this `lu_ranked` records the candidate pool's ids.

The later proposal for 猴 to revise pattern text and pattern selection is not another donkey decision: this mission is complete at that point in the Circus cycle. It now lives in [E-pattern-monkey](../excursions/E-pattern-monkey.md), which consumes the per-frame loop established here without reopening it.

**E3. Standing comes from the carry, by the pattern-posteriors rule.** *(Replaces D4's store half and R6.)*
IF a pattern's count of answers says how often agents called it applied; HOWEVER an agent can write "applied" to anything, and 馬's verdict alone is retrospective; THEN a pattern's standing is counted from carries: carried and taken up count for it, lapsed counts against it, cold counts only against the pick; the standing is a bounded multiplier on 驴's candidate order, neutral for a pattern with no record; BECAUSE the carry is two independent readings of consecutive rounds agreeing or disagreeing, and the three rules (neutral at the prior, multiplies only a positive margin, bounded) are the ones M-pattern-posteriors already argued. Not switched on until the tally has enough: at least five carries on at least twenty patterns.

**E4. The session graph is grown at each frame and kept.**
IF Joe's question is whether the system can model the design a session is making, and "it is a little hard to tell without having some kind of developing graph that builds up the cascade"; HOWEVER the sketch builds the graph once from a finished session, and joins only where 馬 happened to quote overlapping words (13 of 47 patterns attached); THEN when 馬's verdicts for a frame are written, that frame's patterns are added to a stored graph for the session, each attaching to at most two earlier nodes by overlap × (1 + degree); overlap is tried in two ways and both are recorded with their kind: shared quoted words (as in the sketch), and both patterns' quotes falling in the same act of the same frame, using the acts 象 already splits each turn into; a corner edge records both part names, the shared words and the turn ids of the frames, since it is the relation the cascade theory is about; a ground edge is kept for the narrative and is not for export, having no counterpart on the War Machine's side (its joins and `:precedes` are derived and carry no evidence, and nothing there would read an edge that does); BECAUSE attachment in order is what makes it a development and not a summary, and the second kind of overlap is the cheapest answer to the sparseness the sketch showed. Stored as one file per session beside the turn records. No model call.

**E5. The narrative is revised, not rewritten, and only on demand at first.**
IF the graph alone is not something one can discuss; HOWEVER a narration from scratch each time cannot show how the account changed, and 馬's first narration dropped the readings made in retrospect; THEN a reader seat is given the previous narrative, the listing for the frames since, and the rules (five quoted words per claim; a pattern named only with its part; retrospective readings stated; parts that found no words stated; nothing added), and returns the revised narrative, one line beginning "Changed:", and one beginning "The session is mainly about:"; every revision is kept; BECAUSE the sequence of "mainly about" lines is the developing model in its most readable form, and the quote rule is the check 驴 and 馬 already pass. It runs when asked, and at most every eighth frame once it is trusted; one 馬 call each.

**E6. What the work is comes from the words.** *(Replaces R5.)*
The work reading (R13) labels each stretch of frames with its nearest documents. It heads the narrative and is given to the narrator as context, marked as a reading and not a fact. It is not written back to any clock. The clock defect Joe names (a dispatching agent is clocked into the Kimi requisition it minted, where the Kimi seat should instead take the dispatcher's clock) belongs to M-autoclock-in, which is marked done; it is not worked here. Checked on this seat (2026-12-08): after claude-4 minted E-kimi-task-540 at 21:32Z its turn records carry no clock until 22:09Z and then `mission_id` M-pattern-donkey, and the roster shows claude-27 with no mission id, so the defect as Joe sees it in claude-27's buffer was not reproduced from the records and has not yet been written up for that mission.

**E7. One command shows the model.** `M-x pattern-donkey-session` in a REPL buffer opens that session's model: the work reading, the latest narrative with its "Changed:" line, the edges in the order they formed, and the picture. It reads the stored graph and narratives; "narrate now" is a key in that buffer. No page, no polling.

**E8. One switch** (D8, R3). `M-x pattern-mining-mode` writes or removes `~/code/data/minus40/pattern-mining-off`, which the use parser and the rerank already honour; when it writes the file it writes into it the condition for switching back on. The graph and the narrative also stop when it exists.

**E9. The effect test is unchanged** (D9). It remains the only part that can show a pattern changed an outcome. It follows E1 to E5, because its tasks are easier to choose once the tally shows which patterns carry.

**E10. Prediction reads the graph forward.** *(Sharpens D10.)* 驴 is asked for up to three next patterns as before; a second, free prediction is the patterns one `@why` or graph edge away from the nodes added in the last two frames. Both are scored against the next frame's picks, against the baselines of 7% by pattern and 14% by family. Kept only if it beats them.

**E11. Hand-over to the War Machine is an adapter on the War Machine's side; this side stores what the adapter needs.** *(Rewritten 2026-12-08 on claude-27's answer: `futon2/holes/labs/wm-contract/NOTE-session-graph-and-wm-formats.md`, futon2 `75e2d29e3`, read on futon2 main at `a22b448b2`.)*
IF one shared format would spare an export; HOWEVER the War Machine's recruitment record cannot be the session graph's record (its `:because` must be the pattern's own BECAUSE text, its `:judgement` one of strong, moderate, weak, and it needs a relation, a why and a test that a session does not know), and its ids are made on its side from row text; THEN this side stores its own record with the fields listed under "Stored fields" below, and futon2 owns one function from that record to `:wm/pattern-application-v1` events, the record that does fit (mission, row text, pattern, outcome in the same four words, a witness, who, when); BECAUSE the consumer's schema changes on its side, and the rule at a seam is that the consumer reads the producer's record. Not this mission's to build. Blocked on a decision that is the War Machine's: an event is refused as `:not-recruited` unless a manifest recruited that pattern for that row, and 驴's pick is not a recruitment. No click reads application events today, so an export would land in a file that only the promotion join could read.

Four consequences for this design, all adopted:
- **Names.** This side's fields are `verdict` (馬's occurrence or partial) and `quote` (the verbatim words), never `judgement` and `because`, which mean other things on the War Machine's side. The sketch `match_rows.py` is renamed accordingly.
- **Standing is never exported as test history.** The War Machine's score reads stood and refuted, derived from two separate observations. "Applied" and "carried" are not "stood"; E3's counts keep their own names.
- **A row is required to enter.** Every id on the War Machine's want path is made from row text. The work reading (E6) is the step before matching rows inside the matched document, as R12 did; a document without checkbox rows (both excursions claude-27's session tracks) can enter nothing.
- **Only complete squares convert.** The War Machine's square (`:wm/three-halves-square-v1`) refuses a square with any part unmatched, requires each part's text to equal the pattern's part exactly, and pins the source by path and 64-hex sha. 馬 allows a part with no words. Counted over the seven days to 2026-12-08: of 384 patterns 馬 found, 86 (22%) have all four parts on the chain reading; those are 馬's "occurrence" verdicts, and the 298 "partial" ones cannot convert. 馬 already records the pattern file's sha256 on each verdict. The two squares stay two records: the click's is read against the mission before the work, 馬's against a frame after it.

**Stored fields** (so that the adapter is one function): the pattern id; the pattern file's path and full sha256; the frame's turn id, not its index; per use, the outcome word and the agent's text; per part of a double square, the element, the quote, the speaker and the frame's turn id, or the reason none was found; and, where a stretch has been matched to a document row, the mission id and the row's text verbatim.

**E12. A rejection changes later picks through the situation memory that already exists.** *(Added 2026-12-08 on Joe's question: "if wr-11 is a bad selection what do we do about it?")* `futon3c.xiang.lu-memory` already stores one situation→pattern record per 馬 verdict in the minus40 store, and `read-near` scores a pattern over the 10 nearest stored situations (occurrence 1.0, partial 0.5, void -0.5). Measured on the turn records: 3,262 of 3,696 reads returned `no-positive-pattern`, 156 returned a pick. Two gaps explain why a rejection has no lasting effect. (a) The agent's use line is not written to that store; only 馬's verdict is. (b) A negative score can only cancel a positive one; it never removes a candidate that the embedding or 驴 proposed. E12 closes both: the use line is written as a second evidence kind on the same situation (applied and adapted positive, rejected negative, obvious zero), and a candidate whose score over the nearest situations is negative is dropped from the pool before 鹿 ranks. The weights are stated here once and not tuned on the data. Test: replay the 7 recorded rejections with each record excluded from its own neighbours; count how many of the rejected picks would have been dropped, and how many of the 31 used picks would have been dropped wrongly.

**E12 replay, 2026-12-11: hold the negative filter.** The initial run used the archive-only reconstruction; reproduce it with `HF_HUB_OFFLINE=1 TRANSFORMERS_OFFLINE=1 OPENBLAS_NUM_THREADS=2 OMP_NUM_THREADS=2 ../futon3a/.venv/bin/python scripts/lu_e12_replay.py --reconstruct-verdict-vectors` from futon3c against the old snapshot. This is read-only; it writes neither the store nor the sidecar. The replay compared ten neighbours at cosine ≥ 0.35, requiring at least three, with verdict weights +1/+0.5/−0.5 and a single predeclared use-weight assumption (+1 applied/adapted, −1 scope rejection; obvious and text faults are not inserted). A use is embedded against the operator text **where it was shown**, not the earlier quote that produced a pick. Both arms exclude the target record and evidence not yet available at its creation; verdict time is bounded by its write receipt, use time by its settled line.

| Cohort | Targets | Verdict-only negative | E12 negative | Newly negative with use feedback |
|---|---:|---:|---:|---:|
| All settled scope rejections | 51 | 1 | 1 | 0 |
| All settled applied/adapted | 104 | 3 | 4 | 1 |
| `b3a54669` pilot-session scope rejections | 11 | 0 | 0 | 0 |
| `b3a54669` pilot-session applied/adapted | 19 | 1 | 1 | 0 |

The pilot-session subset here uses durable fixed-form lines, not the earlier hand-coded 7/31 sample. Counts measure whether the shown pattern *would* be suppressed if it were a candidate, not whether it was in the current candidate pool. Only one of the 155 targets had any same-pattern use feedback in its ten neighbours. It was `turn-DdWiIs`, an applied pick whose score went from +0.0377 to −0.3808. The sole negative-scored rejected pick, `turn-jwU1Pp`, was already negative from verdicts alone. Neither enabling suppression from verdicts nor adding this use feedback is justified by these data.

**Index defect found during replay.** In the 20,401-row MiniLM snapshot built 2026-12-10, 20,272 rows lacked pattern, status, and record metadata. The direct sidecar join yielded an empty timestamped baseline; discard that run. The table above uses only the membership IDs from that snapshot and reconstructs 7,767 distinct nonblank, receipt-backed verdict rows from the archived producer records, re-embedded with the same MiniLM model. It is a partial, conservative reconstruction, not a claim about live read quality. The next prerequisite for a live E12 test is to trace and fix the sidecar producer, then verify metadata survives from the source evidence to a real neighbour response. Do not teach the live reader to accept malformed rows.

**Producer repair and staged verification, 2026-12-11.** `4a0c1fa69` fixes the live append sender: Clojure was sending record/pattern/status at the top level while Python expected `props`; the resident encoded and stored vectors with empty metadata. It now refuses that old request without mutating the sidecar. The rebuild also now passes the hyperedge API's opaque cursor as `after` (evidence paging still uses the timestamp/id cursor). The sender was reloaded in the canonical JVM and its Python resident restarted successfully. No live index replacement was made.

The actual store rebuilt `data/minus40/embeddings/lu-stage.nJxF4j` to 20,453 rows with complete record/pattern/status metadata and no duplicate IDs (20,483 edges, 30 without a joined evidence row). The separate real MiniLM resident returned formerly blank row `e-lu-413aa480684b17dba647` at cosine 1.0 with record `lon-claude-4-turn-51`, pattern `ukrns/computation-as-exploration`, status `void`. The staged directory lacked 32 IDs present in the old live directory; direct GET confirmed that both evidence and canonical occurrence IDs for all 32 are absent from the current store. Before cutover, reconcile the edge/evidence omissions and the record identity used by self-exclusion: the rebuild currently gets the agent turn ID from the stored evidence body, whereas incremental appends and the live exclusion argument use the turn-store ID. The witness hashes to `turn-qIP3lo`; `turn-c80NsV` shares its agent turn ID and session but hashes to a different situation. Joining only on agent turn ID and session is not sufficient. Do not swap in a rebuilt directory that reintroduces self-neighbours. E12 suppression remains off.

**Exact identity verified, 2026-12-11.** `5bcd330b4` writes the exact `record-id` into new situation evidence and uses the same field for incremental appends. The rebuild uses that field for new evidence; for old evidence it searches the turn archive by session and agent turn, then requires exactly one candidate to reproduce the stored situation hash. An unresolved legacy identity aborts publication. The canonical JVM was hot-reloaded via Drawbridge; resolving and calling `situation-evidence` there for `turn-qIP3lo` returned both `record-id=turn-qIP3lo` and `record=lon-claude-4-turn-51` for the known situation ID. The fresh staged build `data/minus40/embeddings/lu-identity-stage.EVt8nY` has 20,453 complete, distinct rows and uses exact turn-store IDs throughout. Its real resident returned `e-lu-413aa480684b17dba647` normally and when excluding the other file `turn-c80NsV`, but not when excluding `turn-qIP3lo`. Direct lookups returned 404 for the missing evidence of all 30 unpaired occurrence edges; the 32 live-only IDs were also absent at both source endpoints as noted above. The live index was not replaced: promote the verified snapshot under the resident's writer lock after rechecking the live ID delta, preserve the old directory for rollback, and repeat the three queries through the serving JVM after promotion.

**Live index promoted, 2026-12-11 07:31 UTC.** Preflight rechecked the 32 live-only IDs: both their evidence and occurrence GETs returned 404. The verified snapshot has 49 source-backed IDs not in the old index, leaving a net change from 20,436 to 20,453. Through Drawbridge, the unchanged serving JVM (PID 449750) held `read-owner-lock`, rechecked both bundle hashes and the exact ID delta, stopped only its owned Python child, and atomically moved each directory with rollback on probe failure. The old directory is retained as `data/minus40/embeddings/sentence-transformers_all-MiniLM-L6-v2/lu-situations.rollback-20261211T073123Z`. A second Drawbridge request after unlocking independently confirmed 20,453 rows and witness presence `[true, true, false]` for the ordinary query, excluding the other file with the same agent turn ID, and excluding the exact own file, respectively. No E12 negative filter was enabled.

**E12 replay on the repaired index, 2026-12-11: do not ship this negative filter.** The default `scripts/lu_e12_replay.py` now uses the stored MiniLM vectors from the promoted snapshot (20,453 rows, built 07:22:59 UTC), not re-embedded verdict text. It joined 7,800 receipt-backed verdicts; six stored statuses disagreed with the archived verdict and were excluded from both arms rather than assigned an unproved time. All 7,794 remaining joins used exact record and pattern identities. Both arms kept the same rules and excluded the target turn and any evidence that was not yet available. No server state was changed.

| Cohort | Targets | Verdict-only negative | E12 negative | Newly negative with use feedback |
|---|---:|---:|---:|---:|
| Settled scope rejections | 52 | 1 | 1 | 0 |
| Settled applied/adapted | 104 | 4 | 5 | 1 |

The added feedback again flips only `turn-DdWiIs` (applied), from +0.0377 to −0.3808. No rejected target has same-pattern use evidence in its ten neighbours. The only negative rejected target was already negative from verdicts. Thus repairing the index does not rescue this E12 mechanism. Do not tune its weights or enable suppression on these data. For the next measurement, record the actual candidate pool and feedback shown (E2) so the replay can measure whether feedback changes a real pick rather than assuming the shown pattern would have been in that pool.

**E13. The pick is made for the turn it is shown on.** Of the 7 rejections among 38 fixed-form answers, all were 驴's pick for the previous round shown one round later, and by my reading of the reasons 5 say the turn had moved to a different subject. E12 does not help there, because the pattern did fit the words it was picked for. E13: at header time the current operator message is embedded and the previous-round pick is kept only if it is also among the current message's nearest candidates; otherwise the header shows the current message's own top candidate after the E12 filter. Test: same replay as E12, on the 5.

**E13 replay, 2026-12-11: hold the proposed intersection rule.** Over all 133 settled uses whose `pick_source` is `驴/previous-round`, only 18 shown patterns also occur in that turn's stored `embedding_ranked`; 115 do not. The incompatible group contains 83 uses (`applied` 30, `adapted` 53) as well as 28 rejections and 4 obvious answers. The compatible group contains 13 uses, 4 rejections and 1 obvious answer. Thus “keep only if the current embedding also retrieved it” would discard most successful carries while reducing only part of the rejection set. A focused implementation and test passed locally, but was removed before commit or reload after this replay. E13 needs a discriminator measured against uses and rejections, not a hard top-list intersection.

**E14. A cascade is a value with three operations: assemble, score, vary.** *(Added 2026-12-08 on Joe's concern that cascades have tagged names but may not be quick to assemble, score by aspect, or vary; claude-27's answer from the code is `futon2/holes/labs/wm-contract/NOTE-wm-cascade-operations.md`, futon2 `11eaea682` and `85aad0ee3`. I checked that `want-cascade/cascades`, `want-cascade/scoring-inputs`, `want-cascade-acceptance/score`, `want-cascade-scoring/compare-cascades` and `cascade-policy/organise` exist at the stated paths on futon2 main, and that the two I grepped for callers, `scoring-inputs` and `compare-cascades`, have none in src or scripts.)* State on the War Machine's side: assemble and score are pure functions taking milliseconds up to about 12 rows (the scorer's sum has 2^rows terms and it refuses above 20); the assembler chooses nothing, since a cascade is a connected piece of the recruited row/pattern graph; G reads only which patterns sit on which rows and their stood/refuted counts, so two untested patterns on the same row score the same; nothing varies a want cascade; the tag hashes the sorted row ids only. Division of work that follows: this side keeps the attaching step (which pattern goes where, with corner and ground edges and the part matched) and calls `cascades` and `score` for the last step rather than keeping its own. This side adds what is missing there and is needed for the session graph (E4): (a) per-cascade aspect counts: complete squares, unmatched parts by name, corner and ground joins, share of the session's operator text covered by a quote; (b) a neighbour operation over the node list `[{:row-id :pattern}]` (swap for a near pattern, drop, re-attach) whose output `score` can take unchanged; (c) an id that covers patterns and joins, not only rows. Known limit: until pattern fit or test history enters the score, a swap between two untested patterns will not change G; the aspect counts in (a) are what can tell such neighbours apart, and E12's evidence is the route by which fit could enter. Hand-over to claude-27, in the order asked: attachments as (row or sentence, pattern, part matched, shared words); unattached patterns with reasons; corner edges with both part names; the neighbour operation.

### Invariants

I1 to I7 of the first pass hold, with I2 and I3 now about frames only. Added:

- **I8.** A turn with no operator side has no pattern block, no pick and no use.
- **I9.** Every node, edge and narrative sentence can be traced to quoted words on a turn record. An edge records its kind and the words; a narrative claim that fails the string check is marked, not silently kept.
- **I10.** The session graph only grows: a frame's arrival adds nodes and edges and changes none already there, so the graph at frame n can be recovered from the graph at any later frame.
- **I11.** Nothing in the model writes to the turn's clock, the pattern library, or 驴's store.

### Data flow

```
frame recorded ──► header: 驴's pick for the previous round + text + request     [built]
agent replies, last line: Pattern <id>: <outcome> — <text>
turn settles ──► pattern_use                                                     [built]
馬 writes verdicts for the frame (existing event)
  ├─► carry for the pattern shown: verdict over the earlier round × use          [E3, new]
  │     └─► tally (used / misfit / obvious / carried / lapsed / cold / taken up)  [built + new]
  └─► session graph: add this frame's patterns, attach by overlap × (1+degree)   [E4, new]
next frame recorded ──► 驴 rerank: misfits listed [built]; standing multiplier [E3, later]
on demand ──► work reading for the session's stretches                           [E6, new]
          ──► narrative revision from previous narrative + new listing (馬)      [E5, new]
          ──► M-x pattern-donkey-session                                         [E7, new]
```

### Build order

Each line is one packet: one namespace or one command, with its test. Packets go to a Kimi or Codex seat and are reviewed here.

1. **E1**: no pattern block on turns without an operator side. Test: header for a bell has no block; header for an operator turn is unchanged byte for byte. **Built 2026-12-08** (kimi-6, `24f341c08`; reviewed and reloaded by claude-4). Live probe of six headers: operator keeps fact and block; agent bell, park resume, work-orders nudge, unregistered caller and nil caller have neither. Not covered: 驴 and 鹿 still retrieve and rerank for these turns, only the header drops the result.
2. **Replay**: `session_cascade` made incremental (I10) and run over this session and claude-27's at frames 8, 16, 24 and the last, with a narrative revision at each. This is C10's test and the first evidence for Joe's question; it needs no live wiring.
3. **E4 live**: the graph grown on 馬's verdict event, stored per session; the second kind of overlap (same act) measured against the first on the two replayed sessions before it is kept.
4. **E3 carry**: carry computed and added to the tally.
5. **E5, E6, E7**: narrator with revision, work reading, the Emacs command.
6. **E2 additions**: `rejected (text)`, pool ids on `lu_ranked`, the gain line in a weekly report.
7. **E8**, then **E9**, **E10**, **E11** in that order.
8. **E12**, **E13** are moved ahead of items 3 to 7 once their replay has been run: the replay needs no new code in the server and says whether either is worth building.

### What stays open

- **Whether the graph is a cascade in the War Machine's sense.** It is not the same record (claude-27, 2026-12-08): the War Machine's cascade is derived from recruitment for rows and its edges carry no evidence. The session graph keeps its own name. What can cross is per-pattern application events, once the War Machine decides how an interactive pick stands in for a recruitment.
- **How dense the graph must be to carry a narrative.** On this session 13 of 47 patterns attached. Step 3 measures whether act-level overlap changes that.
- **Who reads the "mainly about" lines for C10.** The test as written needs Joe to read four lines per replayed session.
- **The seven replied frames with no use record** (pilot row 23) are still undiagnosed.

### PSR — second pass

#### PSR-3: `snatch/widen-the-cascade-only-on-evidence` for the session graph

- Pattern chosen: snatch/widen-the-cascade-only-on-evidence
- Candidates: snatch/widen-the-cascade-only-on-evidence, cascades/on-the-fly-cascade
- Rationale: admit one pattern at a time on stated evidence (E4's attachment on quoted words), with a
  rule fixed in advance (at most two parents, overlap required). `on-the-fly-cascade` computes a slice
  per query; E4 keeps what was built, which Joe's "developing graph" asks for.
- Confidence: medium. The pattern's stop rule has no counterpart yet: the graph never stops growing.

#### PSR-4: `workshop/revise-patterns-from-observed-use` for sorting misfits

- Pattern chosen: workshop/revise-patterns-from-observed-use
- Candidates: the same; control/agential-pattern-hygiene
- Rationale: classify before responding. E2 keeps two of its six classes (scope mismatch, the
  pattern's own text) because those are the two the pilot log actually met.
- Confidence: medium. Four classes are left out on purpose until a case of one appears.

**DERIVE (second pass) exit: Not met.** The design is stated so that the build order's first three packets could be written from it. Not yet read by Joe; the wiring map covers the per-frame loop only and must be extended to the graph, the carry and the narrative before VERIFY.

## Pilot log

One row per round in which a pattern was shown to claude-4 on 2026-12-07 (session `b3a54669`). "Use" is in the four words, assigned afterwards for rounds before the fixed form existed.

| # | Pattern shown | Source | Use | Defect found | Rectified |
|---|---|---|---|---|---|
| 1 | task-selection/spend-what-the-seats-have | embedding, name only | not read | The header gave no text, so the pattern was not read; its THEN (read usage first) applied to an instruction sent that turn | Text in the header, `09deb2140` |
| 2 | peripherals/pattern-becomes-peripheral | embedding | applied | — | — |
| 3 | fulab/pattern-propose | embedding | rejected: about drafting new patterns | No block appeared: the pattern is a section of a `.multiarg` file with lower-case labels | `4daeeb7dd` |
| 4 | (coverage count after 3) | — | — | 33 patterns with Chinese ids refused by an ASCII-only check | `0ebe7dc9b` |
| 5 | pattern-interpretation/cite-the-source-bytes | embedding, park wake | rejected: about sha-pinned interpretations | Park wakes carry the seat's last pick, unrelated to the wake | Open (D5, C1b) |
| 6 | fulab/clock-out | embedding, park wake | rejected: session was never clocked in | As 5 | Open |
| 7 | operator/reroute-around-the-capped-seat | embedding, work-order nudge | rejected: no seat was capped | As 5; also conclusion and THEN were the same sentence, printed twice | Duplicate fixed, `628de2eb7` |
| 8 | p4ng/pattern-activation | embedding | adapted | 驴 had a closer pick on the record that was never shown | Previous-round swap, `120bd35d2` |
| 9 | war-machine/ambient-pattern-retrieval | 驴, previous round | applied | — | — |
| 10 | devmap-coherence/prototype-alignment-embedding | 驴, previous round | rejected: about the sigil index | 驴's quote matched the word "embedding", not the situation | Open: the quote check accepts any five-word phrase the IF can be read onto |
| 11 | forward-model/the-forward-model-is-a-pattern-cascade | 驴, previous round | adapted | — | — |
| 12 | peripherals/pattern-becomes-peripheral | 驴, previous round | applied | — | — |
| 13 | cascade-live/unattended-work-waits-at-a-named-point | 驴, previous round | applied | — | — |
| 14 | futon-theory/mission-lifecycle | 驴, previous round | adapted | The pattern's state machine (greenfield … done) is not the seven-phase lifecycle in `futon4/holes/mission-lifecycle.md` | Open: which is current is Joe's to say |
| 15 | futon-theory/symbolic-individuation | 驴, previous round | adapted | The THEN pointed to "substructure below", which the header did not show | Sub-sections listed, `628de2eb7` |
| 16 | devmap-coherence/ifr-f0-sati | 驴, previous round | adapted | Conclusion and THEN identical, printed twice; replies used seven forms for the use line | `628de2eb7`; fixed form, `136574a11` |

| 17 | iching/hexagram-49-ge | 驴, previous round | adapted | The first run of the use parser's tests read "Pattern use: applied x/y" as a use of a pattern named "use" | Id must contain a slash, `ef5bf2dbf`. Use parser, text sha and rejections-in-prompt built this round. |
| 18 | operator/say-a-continue-means-follow-the-path | 驴, previous round | applied | Checked: row 17's turn gained `pattern_use` (source `line`, adapted) through the live listener, and this turn's pick carries `shown_text`. ARGUE's survey found the design feeds every rejection to 驴 without classifying it, and has no gain measure | Recorded as revisions R1 to R4 in ARGUE; not built |
| 19 | operator/span-the-turn-boundary-by-chaining | 驴, previous round | adapted | 驴's quote ("the continuity between one turn and another") matched the pattern's title, not its IF (a list of similar items) | Open: same kind as row 10 |
| 21 | problems/undeclared-cascades-cannot-be-audited | embedding, work-order nudge | rejected: a problem node for `@why` edges; the turn closed a work order | The subject was near (cascades), the kind of pattern was not | Cited in ARGUE's cross-reference |
| 22 | snatch/widen-the-cascade-only-on-evidence | 驴, previous round | adapted | MAP had not opened futon3a's arrow store or M-pattern-posteriors; Joe pointed to them | MAP surprise 11; R5 continued; R6 |
| 23 | devmap-coherence/ifr-f3a-piti-audit | 驴, previous round | adapted | First 24 hours of the live loop (to 2026-12-08 21:10Z): 35 operator turns in four seats, every one shown 驴's previous-round pick; 26 fixed-form lines (adapted 14, applied 6, rejected 6); rejections listed in 15 of 驴's reranks, a listed pattern re-picked in none. Seven replied turns have no `pattern_use` | Open: the seven are not diagnosed |
| 24 | devmap-coherence/ifr-f3a-piti-audit (shown a second time) | 驴, previous round | rejected: this turn was about 象 and 馬's turn readings, not futon3a | 驴 picked for the words "The futon3a material you found may be inspiring" in a turn that set futon3a aside | Open. Per-pattern tally requisitioned from kimi-6 (E-kimi-task-540) |
| 25 | meta/sigil-differentiation | embedding, park wake | rejected: about duplicated sigil pairs; the wake was a code review | As rows 5 to 7 (a park wake carries an unrelated pick) | Open (D5). Tally delivered by kimi-6 and reviewed: `futon3c.agency.pattern-tally`, `5b55fab66` |
| 26 | cascade-construction/read-what-exists-first | embedding, work-order nudge | applied | Frame 24's verdicts read against the stored uses: 馬's verdict on a shown pattern mostly concerns the earlier round (17 of 24) | R7 continued |
| 27 | futon-theory/the-woven-form | 驴, previous round | adapted | A first run of the problem belief concentrated on the wrong problem; the right one has no node in the library | R8; the three causes are recorded as requirements |
| 28 | structure/what-problem-is-this-actually-solving | 驴, previous round | adapted | — | R9 and the demo |
| 29 | cascades/on-the-fly-cascade | 驴, previous round | adapted | 馬's situation text for the two hexagram patterns repeats the pattern's own words | Open; R10 |
| 30 | library-coherence/from-argument-to-pilot | 驴, previous round | applied | The narration dropped the retrospective readings | Recorded in R11 as a rule to add |
| 31 | cascades/select-tasks-from-cascade-live | 驴, previous round | adapted | I had declined a match as circular; Joe corrected this | R12: match run, walk written |
| 32 | math-strategy/non-circularity-check | 驴, previous round | adapted | The clock on turn records disagrees with what the turns are about in 15 of 16 clocked segments of claude-27's session | R13; the clock is not usable to name a turn's want |
| 33 | ways-of-working/operator-turns-logged | 驴, previous round | applied | Joe: turns without an operator side should have no pattern; and the clock defect belongs to M-autoclock-in | DERIVE second pass, E1 and E6 |
| 34 | orchestration/recorded-handoff | embedding, park wake | rejected: about recording coding handoffs in a mission's INSTANTIATE; the wake delivered a design answer | As rows 5 to 7 | E1 removes these. claude-27's format answer folded into E4 and E11 |
| 35 | war-room/wr-11-external-applications-carry-predecessor-exemplar-relationships | embedding, park wake | rejected: about promoting an external application to a blueprint; the wake delivered a code review | As rows 5 to 7 | Last such row: this header was built before the E1 reload. E1 reviewed, live |
| 36 | peripherals/read-existing-seam-before-implementing | 驴, previous round | applied: found `lu-memory` already stores situation→pattern evidence before proposing a new store | 驴's quote is from the previous operator message | E12, E13 added to DERIVE second pass |
| 37 | coordination/pattern-search-protocol | 驴, previous round | obvious: candidates, scores and quotes are already stored per render (`ranked`, `embedding_ranked`, `m40_ranked`) | 驴's quote is from the previous operator message and fits it | Two judges compared on 41 answers, same turn: used picks (34) read by 馬 as occurrence 10, partial 22, void 1, not judged 1; rejected picks (7) as occurrence 1, partial 3, void 3. Void separates; partial does not |
| 38 | cascades/on-the-fly-cascade | 驴, previous round | adapted: shaped the question to claude-27 whether a cascade can be built on demand as a plain function | Quote is from the previous operator message | Bell to claude-27 on cascade code |
| 39 | (none shown) | park wake | no line owed | First park wake since the E1 reload: header carried no pattern fact or block | claude-27's answer folded in as E14 |
| 40 | (none shown) | work-orders nudge | no line owed | Header carried no pattern | 馬's partial verdicts split by part matched in the same turn: used picks (24 partials) have THEN matched in 22, IF in 17, HOWEVER in 13, BECAUSE in 2; rejected picks (4 partials) have no part matched in the turn (the partial comes from the chain only). Candidate fit rule for E12's evidence: THEN matched to a quote in the turn the pattern was shown on |
| 41 | cascade-construction/separate-construction-from-meaning-review | 驴, previous round | rejected: about sending a built cascade's semantic claims to the meaning owner; the turn was the operator's name alone | Quote is from the previous operator message; the pick would have fitted that round (the bell to claude-27) | Owner field filled |
| 42 | iching/hexagram-43-guai | embedding (score 0.304) | rejected: the message was the single word "Search"; no obstacle or action in it | A one-word message gives the embedding nothing; a floor on message length or score would have shown no pattern | Owner reading withdrawn |
| 43 | 象/言即行 | embedding (score 0.327) | rejected: the message was the single character "6" | Third fragment in a row; same cause as row 42 | None |
| 44 | pacspine/simple-close | embedding (score 0.3201) | rejected: the message was the single word "Messaging" | Fourth fragment in a row; all three one-word picks scored between 0.30 and 0.33, below every pick logged on a full sentence | None |
| 45 | realtime/single-line-transport | embedding (score 0.3917) | adapted: its IF (multi-line text fragmenting on relay) gave the likely diagnosis of the five fragments, a pasted page arriving one line per turn | First of the fragment picks that said something useful about the turn | Further fragments of this paste get no row |
| 20 | agency/consult-route-via-bell | embedding, park wake | obvious | The pick fit, by luck of the seat's last turn having been a consult by bell; it instructs the operator, and the consult was already done | — Also found this round: bells have no pick on record (MAP surprise 10, open); an existing unused outcome writer (MAP surprise 9) |

Totals for the day (rows 1 to 16): 15 patterns shown; applied 4, adapted 5, rejected 5, not read 1. Seven defects rectified in code, four open. Rejections by source: embedding 4 of 7 shown, 驴 on the previous round 1 of 8.
