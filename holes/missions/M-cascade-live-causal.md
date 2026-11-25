# M-cascade-live-causal: Cascade Live as a causal model of how the work realises benefits

**Status:** OPEN — IDENTIFY drafted 2026-11-25; MAP next (claude-14, with claude-5)
**Date:** 2026-11-25
**Owner:** claude-14 (formal design), claude-5 (Cascade Live staging, R1 generation)
**Serves:** capability K7 (one connected store with stable IDs) and K6 (choosing, abstaining and
closing out); every benefit B01–B17 through the models it holds. The War Machine's belief state
(R1) is generated from it.
**Related:** [M-diagramprover](../labs/M-diagramprover/) (open causal models, `causal/open_theory.clj`),
`notebooks/daxiang_live.clj` §5 (patterns as open causal models), futon2 `holes/labs/wm-contract/`
(R1–R20), futon4 `holes/excursions/E-gcc-schema.md` (closed 2026-11-16; the R1 work of 2026-11-23..25
was clocked there), M-ways-of-working.

**One-line:** At DOCUMENT, and at the end of each War Machine run, the work states a small open
causal model of what it changed and which benefits that moved; glued together along registry and
lexicon names, those models are Cascade Live, and R1 is read from them.

## HEAD — operator anchor

Joe, 2026-11-25:

> R1 is a set of beliefs, and I had proposed that when we get to the document phase of a mission,
> or when the war machine completes its run, we should build some kind of causal structure about
> what has changed ... since work is supposed to align with benefits, I think it would be nice if
> we concluded with some kind of causal model of which benefits were actually realized or how they
> were progressed and that can be ... not necessarily fully solved, but that there's a theory
> whereby the work that we did actually contributes to that benefit ... small causal models, which
> are like patterns.

> any work should be locatable in the graph and then we should be able to say, yes, we're getting
> closer to this benefit, or we've broken it down into steps.

> this is a new mission ... a template is a considerable deliverable [that] didn't exist before ...
> what this is then going to progressively turn Cascade Live into is a causal model for realizing
> the benefits so as we get further confirmation that work progresses some of the benefits ... the
> model has to get updated ... there's going to be an opportunity to do a pretty big backfill here,
> because we've done lots of missions ... working on the Cascade Live using a causal theory we can
> improve its quality.

## IDENTIFY

### The gap

- Cascade Live states benefits, capabilities and gaps (`~/storage/cascade-live/benefits-v1/seed.edn`)
  and, since 2026-11-24, which open items serve which (item 3: 61 links, 292 typed reasons, 3
  benefit-ambiguous). It does not state *how* any work moves any benefit: links are claims with a
  quote, not mechanisms, and a benefit's ladder state is a reading with no causal account behind it.
- R1, the War Machine's belief, is being re-sourced from Cascade Live (contract:
  `~/notes/claude-14/CONTRACT-cascade-live-r1.md`, items 1–6). Item 5, "R1 is kept up to date", needs
  a structure that says which beliefs a change should move; item 6 is the Lean model of belief over
  benefit states. Neither has a causal structure to stand on.
- The R1 work itself had no live META item: it was clocked to E-gcc-schema, closed 2026-11-16.

### First worked case (2026-11-25; `~/notes/claude-14/causal/benefit-models-2026-11-25.md`)

Three open theories glued with `futon3c.diagramprover.causal.open-theory`:
M-text-sidecar (D1 sidecar; posts and benchmark → `b17-received`), B17's ladder
(`b17-witness = b17-received and maintainer-replied`; `b17-realised = b17-witness and
maintainer-reruns`), and this mission's own R1 work (`k7-stable-ids`, `r1-current`). Findings:

1. B17 is evidenced to WITNESS, not the REALISED that seed.edn states: nothing records maintainers
   rerunning the benchmark.
2. B17 was delivered by the MathSE benchmark (E-mathse-xtdb-benchmark), not by M-text-sidecar's D1,
   which serves recall over futon1b and no registry target.
3. seed.edn's "B17 rests on K7", written as a mechanism, makes the glue refuse:
   `:double-mechanism {:b17-received [:m-text-sidecar :seed-foundation]}`.
4. This mission's work moves `k7-stable-ids`; `r1-current` waits on `r1-triggered` (false today).

### Deliverables

- **D1 — home for the R1 work.** Items 1–6 of the R1 contract are tracked here (items 1–4 done
  2026-11-24; 5 and 6 open). Acceptance: each item links its record and its check.
- **D2 — the model template.** For an item with an item-3 link, draft its open theory
  automatically: deliverables (observed, with evidence pins) → target, glued to the target's ladder
  theory; the person closing the mission writes only the mechanism sentences and confirms the
  evidence. Acceptance: drafted for M-text-sidecar, it reproduces the first worked case; a planted
  conflicting foundation edge is refused by the glue.
- **D3 — the update loop.** A model's nodes name R1 entities; an R1 entity event (item 4) flags every
  model holding that node for a re-read; a glue refusal enters R1 as a recorded disagreement, not an
  average. Acceptance: a planted state change flags exactly the models that hold the node.
- **D4 — backfill.** Run D2 over closed and DOCUMENT-phase missions, most recent first, in batches,
  with the falsification discipline of item 3 (stratified samples checked against the documents,
  whole batches accepted or rejected). Output: per benefit, the glued model and its evidenced rung;
  a list of registry edges with no mechanism (as in finding 3) and of ladder states the evidence does
  not reach (as in finding 1). Acceptance: per-batch hold rates; every changed ladder state carries
  its model.
- **D5 — R1 kept up to date (contract item 5).** (a) `r1.bb` reruns when any input it actually reads
  changes, with a measured lag (its real inputs, read from `r1.bb`, not the census's six); (e) a
  ruling traced through the model to its R1 change, using 大象's acts and DiagramProver's model.
  Acceptance: planted input change → event within the stated lag; one real ruling traced end to end.

### Constraints

- Models are small (three to seven nodes) and stated in the same register as patterns; the glue's
  refusals are kept as findings, never resolved by dropping a theory.
- One home per fact: evidence is pinned where it already lives; a model references it.
- A benefit's rung moves only on evidence (the item 2 licensing rules); a model with an unevidenced
  edge says "theorised", not "progressed".
- Verification is by a different modality (glue refusals, planted cases, the turn record), not a
  second reading.

## MAP (questions to answer from the record)

1. Which closed missions have DOCUMENT sections or closure checks with evidence pins usable as model
   inputs, and how many?
2. Where should models live so Giraffe, R1 and mojira-mode can read them: beside the mission doc,
   under `~/storage/cascade-live/models/`, or as Arxana records?
3. Which seed.edn foundation edges have a mechanism in some mission, and which have none?
4. What does a War Machine run's end-of-run model contain (the click's predicted effect versus the
   observed one), and how does it glue to the mission models?

## MAP — findings so far (2026-11-25)

Surveys: `~/notes/claude-14/causal/MAP-diagramprover-survey-2026-11-25.md` and
`MAP-daxiang-survey-2026-11-25.md` (read-only surveys; citations spot-checked).

**Q1 (backfill size).** First count (claude-14, own regex): 381 mission docs, 186 closed, 39 with
a closure section and commit pins. Superseded by claude-5's status census (2026-11-25,
`~/storage/cascade-live/mission-status-census.{json,md}`), which calls futon2's mission-registry
as the one parser: 364 missions in scope, 139 complete (163 with inactive), 182 live; 735 work
items in all. The census also found 31 docs whose Status contradicts a verdict or closure check in
the same doc, 43 Giraffe/registry disagreements, and 243 open items with no real change in 60+
days. The backfill draws its tranche from the census's complete missions, not from the regex.

**Prior DiagramProver models.** Eleven uses. Closest precedents: the Giraffe pass
(`src/futon3c/giraffe/pass.clj`: work items as open theories, glued, evaluated under
`{k-landed true}`; live) and daxiang_live §5–§8 (patterns as open theories, compiled from
flexiarg links). Reuse, not reinvent: the warrant classes of `capability-proof-futon.edn`
(mechanical, replicated, inductive, designed, registered, refused with species); the interchange
JSON read by `dag/load-spec` (arrows with status, mechanism, evidence; checks; assumptions; sensors
kept apart from causal arrows); the exotype rule that every registration names the arrow it tests
and every arrow has a check that fails if it is wrong; model and receipt committed together.

**A correction the template needs.** `scm/evaluate` reads a missing exogenous input as false
(`causal/scm.clj:86-93`), so "no evidence" would read as "refuted". Giraffe added a three-valued
`:undetermined` pass for this; benefit models need the same (B17's `maintainer-reruns` is unknown,
not false).

**大象 as the observed layer.** It already gives acts per turn, acceptances linked to the offers
they accept, and commits linked by `:carries-out` to the offer they fulfil (`xiang/turn_acts.clj`
`session-acts`, `turn-ports`; stored on turn records). Missing for "ruling → document → R1":
no `:ruling` kind (rulings arrive as `:constrain`, `:accept`, `:approve`); commit acts carry sha and
subject only, no paths; R1 reads nothing from turns; no 大象 run over a session has produced a
DOCUMENT/PAR. Measured: kernel links 86% correct but 12% recall of labelled closes
(M-象-2000.md:2927), so acts are evidence, not a complete record.

**Lesson carried in.** Mechanisms in every prior model were authored from prose, never mined; the
backfill (D4) will be the first attempt to draft them from mission records, and its falsification
samples are what will say whether drafting holds.

## DERIVE — R1 inside G first (Joe, 2026-11-25)

Joe: "before we go off building an elaborate causal model, I want to make sure that we
understand how R1 is actually used in the war machine and whether that needs any upgrades,
and whether those upgrades can be supplied in an AIF-compliant way"; then "there is only one
AIF-compliant implementation that's just given two different tasks so R1 for beliefs, if it's
relevant to Selection, R1, should also be relevant to action in the inner loop"; and the
liability: "we haven't deleted the old outer loop or stuff related just to selection code we
would want to go about that carefully".

- Survey: `~/notes/claude-14/causal/R1-usage-in-WM-2026-11-25.md`. Two things are called R1:
  the carried, updated belief (`futon2.aif.belief`, 417 stack sections) never reaches G; the
  belief G uses is a point mass rebuilt from facts each click, never carried or updated.
- Lean first (mathlib4 `c14/cascade-outcome-type` c680593f8a,
  `DarkTower/WarMachine/BenefitBelief.lean`): R1 as Dirichlet counts over benefit rungs, a
  modality any lane joins (`withRung`, `risk_with_rung`), a policy-dependent prediction
  (`serving_raises_realised`), carry and update (`observe_raises`, `total_observe`,
  `observe_other`), and the control `belief_ne_point`.
- Next in Lean: the rung as a factor of `CandidateN`'s hidden state, so B acts on tokens and
  rungs jointly and both lanes' G start from R1; then the Clojure port.
- Retirement, done carefully and only after the port: the strategic belief (`futon2.aif.belief`)
  as a selection input, `outer_score`, and selection-only code paths that duplicate the shared G.
