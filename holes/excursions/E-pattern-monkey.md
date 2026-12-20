# E-pattern-monkey: turn settled pattern use into pattern maintenance

**Status:** OPEN — feedback, selection rerouting, and adaptation notes live (2026-12-16).
**Parent:** [M-pattern-donkey](../missions/M-pattern-donkey.md), whose completed per-frame loop is this excursion's input rather than its scope.
**Operator:** Joe. **Written by:** codex-38.
**Hazel room:** `/home/joe/storage/cascade-live/hazel-harness/pattern-monkey/room.hz`

## HEAD

Joe, 2026-12-16:

> "since we are feeding patterns through every turn into the working agent, we could do a better job of gathering the metadata like \"rejected\" or \"applied\" and we could possibly ask 猴 to actually *update the pattern text* as well as repoint pattern selection accordingly. 猴 is supposed to be ascertainingthe operator focus, and I'd say contributing to pattern mining and pattern-selection-improvement would be one way to not only understand my focus but improve it"

Joe then located the work in the Circus cycle:

> "technically we should put this material into a linked E-pattern-monkey excursion, b/c the donkey is done at this point in the cycle"

## Existing seam

The existing settle path already has the required moment and most of the evidence. 猴 runs only after an operator frame has both a landed reply and a settled reading. The frame records the pattern shown and its pinned text, and `pattern_use` distinguishes `applied`, `adapted`, scope `rejected`, `rejected (text)`, and `obvious`.

The missing evidence is the exact candidate pool. M-pattern-donkey E2 requires its ids, but `lu_rerank/rerank` currently retains only `pool-n`, the final `ranked` rows, and `rejections_shown`. 猴's audited focus snapshot also excludes `proposed_patterns`, `lu_ranked`, and `pattern_use`, so the focus result cannot yet show that it read the operator-turn feedback channel.

## Smallest protocol change

猴 makes one immutable **pattern-feedback observation** for the settled frame:

```clojure
{:schema :hou/pattern-feedback-v1
 :turn-id "turn-..."
 :focus-id "hou/focus/..."             ; focus header from the same frame
 :selection {:shown-pattern "family/id"
             :shown-sha256 "..."
             :source "驴/previous-round"
             :candidate-ids ["..." ...]
             :ranked [{:id "..." :rank 1 :quote "..."}]
             :rejections-shown ["..." ...]}
 :use {:outcome "rejected"
       :rejection-kind "text"           ; absent for a scope rejection
       :text "why the agent classified it so"}
 :diagnosis :pattern-text                ; or :selection, :both, :none
 :pattern-change {:expected-sha256 "..."
                  :replacement-text "..."} ; only for :pattern-text/:both
 :selection-change {:op :demote          ; :promote, :demote, :exclude
                    :pattern "family/id"
                    :focus-relations [["M-..." :focus]]
                    :reason "..."}}       ; only for :selection/:both
```

Text and selection remain separate diagnoses. `rejected (text)` supplies direct evidence for `:pattern-text`; an ordinary rejection supplies direct evidence for `:selection`; applied, adapted and obvious uses are retained as positive or neutral observations rather than silently turned into edits. 猴 may infer `:both` or propose a replacement only when it cites the turn evidence in `:text`. The observation never rewrites history, and `shown-sha256` identifies the bytes the agent actually judged.

## Application protocol

Applying the observation is a second, explicit step, not mutation inside focus publication. A text change is compare-and-swap against `expected-sha256`, edits the canonical flexiarg projection, runs its structural validation, and creates a new revision while the observation continues to name the old sha. A selection change writes an adjudication consumed by candidate generation or ranking; it does not edit pattern prose.

Either application appends a receipt to the observation (`:applied`, `:refused-stale`, or `:refused-invalid`) with the resulting revision or selection-rule id. This permits later automatic application without giving a stale frame permission to overwrite newer pattern work.

## Order of work and closure test

1. Retain `candidate-ids` in `lu_ranked`.
2. Include `proposed_patterns`, `lu_ranked`, and `pattern_use` in 猴's audited snapshot.
3. Publish `:hou/pattern-feedback-v1` beside, rather than inside, the existing `[:hou/focus 1]` header.
4. Add independently gated consumers for text changes and selection changes.

The first three steps make the learning signal complete and replayable. They do not close the excursion. Closure requires an inference result that changes when the typed `pattern_use` channel is present and does not change when that channel is withheld, followed by a replay showing that `:pattern-text` and `:selection` diagnoses predict their respective adjudications. Automatic application remains off until that result exists.

## First live slice (2026-12-16, codex-38)

Built in `futon3c.arxana.pattern-feedback`, `futon3c.agency.pattern-use`, and `futon3c.xiang.lu-rerank`:

- `lu_ranked.candidate_ids` now retains the exact pool given to 驴.
- A settled fixed-form use is written as `[:pattern/feedback 1]`, with endpoints to the 猴 focus header, operator-turn evidence, and the exact content-addressed pattern revision shown in the prompt.
- The feedback content retains outcome, text/scope distinction, explanation, shown source, and candidate ids. This is the application/refusal backlink on the pattern revision.
- Because focus publication and use parsing are asynchronous siblings, the feedback writer waits with bounded retries for the focus header; it never invents or retrospectively reconstructs that link.
- Scope refusals remain input to 驴's next rerank. A controlled test makes the rerank choose `q/b` with the typed refusal and `q/a` when the feedback channel is held absent. Text faults do not enter that selection feedback.

The changed canonical namespaces were reloaded into the master futon3c JVM and the pattern-use listener was re-registered. The generated futon1b join-shape snapshot now admits `[:pattern/feedback 1]`, and `futon1b-arxana` was reloaded from its canonical checkout. This makes feedback publication, graph queries, and selection adjustment live for newly settled turns.

The follow-up slice adds `futon3c.agency.pattern-maintenance`. An `adapted` use adds a `?evidence(adaptation)` line carrying the turn id and explanation inside the shown pattern's THEN clause. It resolves both standalone flexiargs and an exact `@arg` section in a multiarg; compares the section bytes with the sha shown to the agent; parses every resulting block through `futon.flexiarg.projection`; and atomically replaces the file only after those checks pass. The turn record retains an applied or typed-refusal receipt under `pattern_maintenance`. A stale revision and a pattern that was not actually shown are tested bad cases. This editor was reloaded and the live listener re-registered on 2026-12-16.

**2026-12-20 correction.** `automatic_application_is_gated` was false from
2026-12-16 until this correction: live listener wiring passed `adapt!`
unconditionally. The pattern-text consumer is now independently off by default;
an adapted observation receives a `:withheld :text-consumer-gate-off` receipt
containing the proposed pattern id, shown digest, and evidence line without
editing the library. Explicitly enabling that consumer restores the existing
compare-and-swap and validation path. This establishes the fact for the text
consumer only; no selection-consumer gate or diagnosis record is claimed here.

## Invariants

- The donkey's per-frame pick/show/use loop is an input and is not reopened here.
- A use report is an observation, not proof that the pattern caused the outcome.
- Pattern-text revision and selection revision have different consumers and receipts.
- Every proposed text edit names the exact pattern bytes judged by the agent.
- 猴's focus publication remains immutable; maintenance acts are linked records.
- No missing candidate trace may be reconstructed from a later index.
