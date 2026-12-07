# M-pattern-donkey: show that retrieved patterns are useful, and make picking them improvable

**Status:** MAP (2026-12-07)

**Type**: Mission
**Lifecycle**: HEAD (2026-12-07, operator turns verbatim) → IDENTIFY (written 2026-12-07 by claude-4, not yet read by Joe) → MAP (begun 2026-12-07 with the measurements taken that day). Phases per `futon4/holes/mission-lifecycle.md`.
**Owner**: not yet named by Joe. Written by claude-4 at Joe's request (2026-12-07: "we could formalise a plan in M-pattern-donkey.md").
**Related:** [M-象-2000](M-象-2000.md) (owns 驴's rerank, the turn records and the prompt-line seam; owner claude-16), [M-repl-circus](M-repl-circus.md) (closed; open items in [E-circus-in-practice](../excursions/E-circus-in-practice.md)), [E-prove-memory-useful](../excursions/E-prove-memory-useful.md) (the same gap, for memories), futon3a `holes/TN-pattern-index-sidecar-2026-11-11.md`, `futon3/library/pattern-mining/`.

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

1. **Turns without an operator.** Park wakes and bells have no turn record, so 驴 does not run for them and the header carries a stale embedding pick. Those are the turns the occasion above consisted of. Joe's order of work puts them after the interactive case is shown to work, not first.
10. **The gears between 驴 and 蜴 are not written down.** Which animal is which gear, what 蜴 does, and what a cascade must show in interactive use before it is trusted on unattended turns.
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

Facts gathered on 2026-12-07 are entered below. Open questions are unchecked.

### Survey questions

- [x] **Q1. When is the header's pattern retrieved, and from what?** At the end of the agent's turn, by an embedding search over the first 200 characters of the operator's message plus the first 200 of the reply (`dev.clj`, `perform-context-retrieval!`). It is cached per seat and shown on the next header.
- [x] **Q2. When does 驴 pick, and is the pick shown?** About 14 seconds after the operator turn is recorded (median whistle 11.7 s). The header for that turn has already been built. Before `120bd35d2`, 2 of 53 headers showed it.
- [x] **Q3. What do 馬's verdicts say?** See the IDENTIFY table. A verdict judges whether the operator's words instantiate the pattern, which is a different question from whether the pattern would help the agent.
- [x] **Q4. Does the previous turn predict the next pick?** Over 2,540 consecutive operator-turn pairs in 76 sessions: same top pick 3%; next top pick among the previous picks 6%; among graph neighbours of the previous picks (median 25 candidates) 7%; among next-in-session neighbours only 4%; same family 8%; family among the previous picks' families 14%. The graph's next-in-session edges may have been mined from some of the same sessions.
- [x] **Q5. What does futon3a already provide?** Search by text exists (`notions_search.py`, `pattern_index.py search`). Pattern parts exist in the index's `pattern` table (read from the script's description, not queried). Recording a pick half exists (`musn-select`, the sidecar) and lacks fields for turn record, quote and candidates. Graph neighbours and pattern history are not in futon3a. There is no MCP code.
- [ ] **Q6. How many agent turns per day have no turn record** (park wakes, bells), per seat? This sizes tension 1.
- [ ] **Q7. Can 狗's use check be reused for patterns as it stands,** or does it depend on memory-specific matching ("shared distinctive bigrams")?
- [ ] **Q8. Where is claude-27's work on patterns in automated use recorded,** and which of its records (selection, scoring before the click, outcome) have an interactive counterpart?
- [ ] **Q9. What does one 驴 call cost,** and what would a tool loop of several steps cost per operator turn at current volumes?
- [ ] **Q10. How often has a header pattern line been written in replies since `09deb2140`,** and how many say "applied"?
- [ ] **Q11. What do the `futon3/library/pattern-mining/` patterns and README ask of this mission,** including the unanswered admission-standard question?
- [ ] **Q12. Which tasks from the record have a failing baseline** that a named pattern would have changed? Candidates: the seat-usage case in HEAD; the paper-printer coordinator's missing goal table.
- [ ] **Q14. What are the gears between 驴 and 蜴,** in order, and where is 蜴 defined? As of 2026-12-07 the character appears in no file under futon3c, futon0, futon3 or futon4 except the animal menu added that day.
- [ ] **Q13. Is `prev_operator_turn_id` on the record before the header is built in every case?** One live turn showed it was.

### Ready vs missing (as known so far)

| Ready (no new code) | Missing (the work) |
|---|---|
| Pattern text in the header, with instruction | Use row on the turn record (C2) |
| 驴's rerank per operator turn, with quotes | 驴 or any pick on turns with no operator (C1) |
| 驴's pick for the completed round in the next header | Joe's display showing the same pick as the agent's header |
| 馬's verdicts; 驴's store of them in Minus40 | Use rows reaching 驴's store and rerank prompt (C4) |
| Embedding search and SQLite index in futon3a | Neighbours, history and pick recording as tools; call log (C3) |
| 狗's use check for memories | The same for patterns |
| Offline replay script for 驴 | Effect task set (C5); weekly rate script (C6) |
| Off-switch files for 驴 and for the previous-round swap | One toggle command (C7) |
| Measured prediction baseline | Prediction at turn end and its scoring (C8) |

### Surprises

- 驴's better pick existed for nearly every operator turn and was shown for almost none, because of a 14-second race.
- 馬 was down for most of two weeks and nothing reported it.
- futon3a was designed to log selections with reasons and has not been written to since August.
- M-象-2000, which owns this seam, is owned by the coordinator whose programme was the occasion for this mission.

**MAP exit: Not met.** Q6 to Q14 are open.
