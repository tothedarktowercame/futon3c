# M-pattern-donkey.md rows matched to session b3a54669

10 rows; 29 frames; 49 patterns 馬 found; 23 placed on a row, 26 below the floor (0.06).

## Which row each frame worked on, by words

| Frame | Row | cosine | margin over next | shared words |
|---|---|---|---|---|
| 1 | (none above floor) | 0.034 | 0.003 | history, machine, applied |
| 2 | (none above floor) | 0.058 | 0.02 | rate, time, read |
| 3 | C6 | 0.072 | 0.015 | rate, measure, report, script, read |
| 4 | (none above floor) | 0.033 | 0.007 | case, three, same |
| 5 | (none above floor) | 0.037 | 0.008 | seat, both |
| 6 | C5 | 0.065 | 0.017 | seat, pass, task, effect |
| 7 | (none above floor) | 0.056 | 0.003 | fit, line, applied |
| 8 | C4 | 0.089 | 0.019 | ranks, instance, situation, times, live |
| 9 | C7 | 0.172 | 0.103 | mode, off, toggle, header, runs |
| 10 | C7 | 0.083 | 0.031 | header, toggle, call, runs, check |
| 11 | (none above floor) | 0.058 | 0.006 | history, picked, interactive, applied, recorded |
| 12 | C8 | 0.139 | 0.082 | level, family, scored, beats, prediction |
| 13 | C5 | 0.129 | 0.02 | succeeds, fails, tasks, seat, given |
| 14 | C9 | 0.133 | 0.06 | history, war, machine, offered, interactive |
| 15 | C2 | 0.088 | 0.023 | given, row, reason, line, applied |
| 16 | (none above floor) | 0.045 | 0.001 | picked, machine, interactive, recorded, cascade |
| 17 | (none above floor) | 0.048 | 0.003 | fit, given, applied, line |
| 18 | C7 | 0.113 | 0.033 | mode, header, toggle, check, call |
| 19 | C7 | 0.08 | 0.014 | byte-identical, mode, off, header, check |
| 20 | C9 | 0.077 | 0.023 | requires, candidate, hand-over, recorded, map |
| 21 | C9 | 0.139 | 0.111 | offered, war, history, interactive, machine |
| 22 | (none above floor) | 0.056 | 0.014 | row, fit, record, applied, line |
| 23 | C4 | 0.083 | 0.02 | feedback, recurs, situation, next, kind |
| 24 | (none above floor) | 0.055 | 0.025 | answers, script, naming, words, session |
| 25 | (none above floor) | 0.041 | 0.004 | family, prediction, recorded, next |
| 26 | C1b | 0.06 | 0.005 | taken, order, same, work |
| 27 | (none above floor) | 0.044 | 0.007 | seat, pass, found, both, recorded |
| 28 | C2 | 0.083 | 0.03 | row, reason, record, applied |
| 29 | (none above floor) | 0.032 | 0.014 | kind, same |

## Row by row

### C1 Delivery

In a session with the mode on, every agent turn that answers an operator turn has a record naming the pattern whose text was in its header, or stating in words that there was none. A script over one day's records reports the share; the target is 95%.

Frames whose words are nearest this row: none

- `devmap-coherence/ifr-f1-dhammavicaya` (馬: partial; not answered by the agent; cosine 0.119; shared: stating)
  - because (reply, frame 22, as its B): "I did not run any of the futon3a code or read the cascade constructor."
- `cascades/on-the-fly-cascade` (馬: partial; agent at frame 27: adapted; cosine 0.066; shared: script, whose, records, record, session)
  - because (reply, frame 24, as its I2): "I ran this as a throwaway script over the record files; it is not built or tested"

### C1b Delivery on unattended turns

The same for park wakes and bells. Per Joe's order of work this is taken up after C2, C4 and C5 hold for operator turns.

Frames whose words are nearest this row: 26

- frame 26, Joe: "If you retroactively look back at all of the patterns that were selected on this session you'd have a collection, in order."
- frame 26, agent: "That is a narrativisation of the kind you describe, taken from the words and not from the `problems/` nodes."

- `cascade-live/unattended-work-waits-at-a-named-point` (馬: partial; not answered by the agent; cosine 0.155; shared: wakes, delivery, bells, hold, park)
  - because (reply, frame 14, as its B): "C1b covers park wakes and bells and comes after use"
- `war-room/wr-18-war-machine-is-demonstrated-not-hypothesised` (馬: partial; not answered by the agent; cosine 0.116; shared: unattended, work)
  - because (reply, frame 3, as its I1): "The footer says 54 turns without you."
- `futon-theory/mission-scoping` (馬: partial; not answered by the agent; cosine 0.06; shared: delivery, work)
  - because (reply, frame 14, as its I2): "delivery is split. C1 covers turns that answer you"

### C2 Use record

Each of those turns has a use row: applied, does not fit with the reason, or no line given.

Frames whose words are nearest this row: 15, 28

- frame 15, agent: "- **狗's use check:** reusable for patterns as a fallback when no line is given."
- frame 28, agent: "The War Machine builds a cascade from a recruitment record: for each open row of a mission, the patterns a reader judged to bear on it, each with a reason."

- `features/operator-turns-enter-the-observation-vector` (馬: partial; not answered by the agent; cosine 0.117; shared: fit, applied, line)
  - because (reply, frame 8, as its I2): "The verdict judges your sentence, not the agent's work"
- `futon-theory/derive-exits-on-a-minted-sorry` (馬: partial; not answered by the agent; cosine 0.084; shared: given)
  - because (reply, frame 18, as its I1): "DERIVE is begun in the mission file"
- `problems/operator-turns-become-inference-observations` (馬: partial; not answered by the agent; cosine 0.066; shared: row, record)
  - because (reply, frame 8, as its B): "Each verdict row, void ones included, becomes a situation→pattern record"

### C3 Trace

For any pick, one command prints the queries made, the candidates seen, the quote, and the use row that followed.

Frames whose words are nearest this row: none

- `devmap-coherence/prototype-alignment-embedding` (馬: occurrence; not answered by the agent; cosine 0.097; shared: trace, made, quote, candidates, pick)
  - because (reply, frame 11, as its I2): "It does not keep which candidates 驴 saw, why the others lost"

### C4 Feedback

A constructed case: a pattern recorded as not fitting three times for one kind of situation ranks lower the next time that situation recurs. Then one live instance of the same.

Frames whose words are nearest this row: 8, 23

- frame 8, Joe: "Well, patterns are retrieved from an embedding in the first instance and via a 驴 agent in the second, though I think only the embedding-based one is shown to me."
- frame 8, agent: "- **驴 retrieval reads them back.** It ranks by patterns that were positive in neighbouring situations."
- frame 23, Joe: "The futon3a material you found may be inspiring but I am also not totally fresh on what it does or how it satisfies the requirements of our situation"
- frame 23, agent: "A session's cascade is then the patterns applied or adapted under one clocked mission, joined where a pattern recurs across missions."

- no pattern placed here

### C5 Effect

A set of tasks on which a seat without the pattern fails and a seat given it succeeds, with the pattern as the deciding fact. Pairs where both pass do not count. If no such task can be found, that is recorded as the result.

Frames whose words are nearest this row: 6, 13

- frame 6, agent: "Its stated reason is "a task selected for a seat that cannot run it is not selected; it is queued to fail.""
- frame 13, agent: "**Effect:** tasks where a seat without the pattern fails and a seat with it succeeds."

- `coordination/capability-gate` (馬: occurrence; not answered by the agent; cosine 0.073; shared: tasks, seat)
  - because (reply, frame 5, as its I1): "Which seats are on Fable"

### C6 Rate over time

One script reports, per week, the applied rate from C2 and the effect measure from C5. "Progressively better" is read from that report.

Frames whose words are nearest this row: 3

- frame 3, agent: "claude-16 gave its clear rate only when you asked."

- `social/ARGUMENT` (馬: occurrence; not answered by the agent; cosine 0.097; shared: rate)
  - because (reply, frame 2, as its B): "adding a rate check to every wake payload"
- `control/agential-efficiency-measurement` (馬: occurrence; not answered by the agent; cosine 0.097; shared: rate, report, time)
  - because (reply, frame 2, as its I2): "so it had the data and was not looking at it"
- `peripherals/pattern-becomes-peripheral` (馬: occurrence; not answered by the agent; cosine 0.097; shared: progressively, better, effect)
  - because (operator, frame 13, as its I1): "we could get not only better but progressively better behaviour out of them"
- `gauntlet/teaching-inversion` (馬: partial; not answered by the agent; cosine 0.075; shared: report, read)
  - because (reply, frame 3, as its B): "Every report ends with the goal count."

### C7 Toggle

With the mode off, the header is byte-identical to a header with no pattern, and no 驴 call or use check runs.

Frames whose words are nearest this row: 9, 10, 18, 19

- frame 9, Joe: "Maybe there could be a M-x pattern-mining mode that we turn on and off with a toggle, so that I could decide whether or not we do the pattern mining operations."
- frame 9, agent: "🈸 (one decision) Shall I build steps 1 to 3 now, with the mode off by default until you switch it on?"
- frame 10, agent: "If it is not, the header stays on the embedding pick."
- frame 18, Joe: "㊢: this is interesting as a failure mode that we may want to rectify so that we make continual improvement as we work, alongside the mission deliverables."
- frame 18, agent: "| Not read (the first, before the text was in the header) | 1 |"
- frame 19, agent: "With none, the prompt is byte-identical to before."

- `musn/read-aif-plus-one` (馬: partial; not answered by the agent; cosine 0.073; shared: header)
  - because (reply, frame 6, as its I1): "What reaches me in the turn header is one line"

### C8 Prediction

Next-step candidates are recorded at turn end and scored on the next turn. The feature is kept only if it beats 7% at the pattern level or 14% at the family level.

Frames whose words are nearest this row: 12

- frame 12, Joe: "㊬: I suppose the eventual interesting idea here is "next pattern prediction" b/c war-machine/ambient-pattern-retrieval into devmap-coherence/prototype-alignment-embedding (the current example) may or may not predict what I am trying to say here in this turn, though it might not be that far off)."
- frame 12, agent: "**Keep it only if it beats the table.** If the predicted set does not beat 7% at the pattern level or 14% at the family level, it is not worth its tokens."

- `forward-model/the-forward-model-is-a-pattern-cascade` (馬: partial; not answered by the agent; cosine 0.108; shared: level, beats, candidates, next, prediction)
  - because (reply, frame 12, as its B): "If the predicted set does not beat 7% at the pattern level"
- `futon-theory/symbolic-individuation` (馬: partial; not answered by the agent; cosine 0.075; shared: level)
  - because (operator, frame 16, as its I1): "all presuppose the previous ones in that line on some level"

### C9 Hand-over to the War Machine

One cascade with a recorded interactive history (picked, applied, and effective under C5) is offered to the War Machine as a candidate, with that history attached. What the War Machine requires of it is a MAP question (Q8).

Frames whose words are nearest this row: 14, 20, 21

- frame 14, Joe: "What I'd like to see eventually is the full-on automation of the War Machine being scaffolded by cascades that have proven themselves in interactive sessions."
- frame 14, agent: "C9 is new: one cascade with a recorded interactive history is offered to the War Machine with that history attached."
- frame 20, agent: "- **Not done.** The have → want arrow that `futon-theory/derive-exits-on-a-minted-sorry` requires is written in the file but not minted in the arrow store; I did not find the command."
- frame 21, Joe: "You could ask claude-27 for help with the cascade aspect"
- frame 21, agent: "What the War Machine would require of a cascade offered from interactive history (criterion C9), and whether an entry point for one exists."

- `cascades/select-tasks-from-cascade-live` (馬: partial; not answered by the agent; cosine 0.267; shared: history, war, offered, machine, interactive)
  - because (reply, frame 14, as its B): "one cascade with a recorded interactive history is offered to the War Machine"
- `iching/hexagram-26-dachu` (馬: partial; not answered by the agent; cosine 0.143; shared: hand-over, interactive, war, machine)
  - because (reply, frame 14, as its B): "interactive first, 驴 the lowest gear and 蜴 the highest"
- `snatch/widen-the-cascade-only-on-evidence` (馬: partial; agent at frame 22: adapted; cosine 0.093; shared: hand-over, cascade)
  - because (reply, frame 20, as its I1): "The design has no entity for a cascade."
- `war-machine/ambient-pattern-retrieval` (馬: occurrence; not answered by the agent; cosine 0.092; shared: history, war, machine, applied, recorded)
  - because (reply, frame 15, as its B): "nothing writes one while work is done"
- `futon-theory/the-woven-form` (馬: partial; agent at frame 25: adapted; cosine 0.073; shared: war, machine, interactive, cascade, recorded)
  - because (operator, frame 14, as its I1): "full-on automation of the War Machine being scaffolded by cascades that have proven themselves in interactive sessions"
- `cascade-construction/separate-construction-from-meaning-review` (馬: partial; not answered by the agent; cosine 0.071; shared: war, machine, question, cascade)
  - because (reply, frame 21, as its B): "I will fold what the answer settles into the mission's entity table"

## Patterns found in the session and placed on no row

`operator/grant-the-go-ahead`, `peeragogy/roles`, `war-machine/ideal-actual-gap`, `agent/student-dispatch`, `workshop/progress-is-a-witnessed-state-change`, `futon-theory/retrospective-stability`, `task-selection/spend-what-the-seats-have`, `coordination/pattern-search-protocol`, `control/agential-pattern-hygiene`, `devmap-coherence/ifr-f3a-piti-audit`, `futon-theory/mission-lifecycle`, `operator/continue-against-a-named-curriculum`, `devmap-coherence/ifr-f0-sati`, `iching/hexagram-20-guan`, `iching/hexagram-64-weiji`, `iching/hexagram-49-ge`, `operator/say-a-continue-means-follow-the-path`, `math-strategy/missing-dependency-protocol`, `operator/span-the-turn-boundary-by-chaining`, `problems/undeclared-cascades-cannot-be-audited`, `task-selection/the-operator-asked`, `structure/block-as-futonic-revolution`, `structure/what-problem-is-this-actually-solving`, `process-coherence/is-this-even-a-problem`, `problems/most-patterns-have-no-globally-recognised-rationale`, `library-coherence/from-argument-to-pilot`
