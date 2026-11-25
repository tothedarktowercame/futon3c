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

## Worked example: B17 as a cookie-jar case (plain language; Joe, 2026-11-25)

Joe: "if I see someone with their hand in the cookie jar, and then I go over and I later see that
there are no cookies in the cookie jar, I think I could probably start to make a theory that the
previous person who had their hand in the cookie jar may have taken the last cookie ... I'm just
feeling a bit confused about what we're mixing here, between what's observable and how it relates
to causal R1 models ... it may be that R1 beliefs need to be teased apart a little bit further."

Three things are kept apart: what was seen (observations), what is true but unseen (hidden
states), and the model that links them (A: how a hidden state shows up in what we see; B: how one
thing brings about another). R1 holds beliefs about hidden states only, in two parts: where things
stand (R1-state) and how strongly we believe each causal link (R1-cause).

**The benefit.** B17: "Maintainers of an outside project received a reproducible benchmark that
turned design choices into tests they can rerun." Cascade Live says REALISED.

**1. What was seen** (each dated and sourced; read 2026-11-25 from GitHub's public API, xtdb/xtdb
issue #5637, and from futon1b's history):
- o1. 2026-05-23: jarohen (XTDB) opens #5637, "Text indexing", with design notes.
- o2. July 2026: an FTS5 text-index sidecar for futon1b is built and accepted (futon1b
  `ea696ce`…`706f16d`; M-text-sidecar D1).
- o3. 2026-07-16: Joe's account comments on #5637 describing the sidecar design.
- o4. 2026-07-20: jarohen replies: "I broadly agree with the decisions you've made here".
- o5. 2026-08-24 and 2026-09-03: the benchmark is published (hyperreal blog post; public repo
  tothedarktowercame/mathse-xtdb-benchmark), and Joe's account links it on #5637.
- o6. Since 2026-09-03: no further comment on #5637; the benchmark repo has 0 stars, 0 forks, 0
  issues; no xtdb/xtdb code mentions it; the only xtdb issue that mentions it is #5637 itself.
- o7. The issue's "updated" time is 2026-11-24, but its timeline shows no event after 09-03.
  Something changed that we cannot see (an edit or a reaction, perhaps).

**2. What is true but unseen** (hidden states):
- s1. Did the maintainers *receive* the benchmark: did someone at XTDB read it?
- s2. Did they *use* it: rerun it, or turn it into tests?
- s3. Did it change a design decision?
B17's rung is a summary of these: received is WITNESS; used as tests is REALISED.

**3. The model.**
- B (how things bring each other about): building the sidecar (o2) makes a design comment possible
  (o3); posting on the maintainer's own issue makes the maintainer reading it likely (s1);
  publishing a reproducible benchmark (o5) makes using it possible (s2), not certain; using it
  makes a design change (s3) possible.
- A (how the unseen shows up): if a maintainer read the post (s1), a reply is likely; o4 is such a
  reply, to o3. If they used the benchmark (s2), we would expect traces: a reply to o5, a star or
  fork, a test or commit that cites it, a mention in a later issue. None of these is seen (o6).
  Absence is weak evidence, not proof: they could have run it without leaving a trace.

**4. What follows** (the cookie-jar step):
- s1 for the design comment: well supported. o3 then o4, in that order, on the same issue, and o4
  answers o3's content. This is the hand in the jar and then the empty jar: the order in time and
  the fit of the reply make "jarohen read our design and agreed" the best explanation.
- s1 for the benchmark itself: not shown. o5 has no reply. That a maintainer read the
  2026-09-03 comment is plausible (it is their issue) but unobserved.
- s2 and s3: no support, and o6 counts slightly against. The belief stays near where it started,
  with low precision.
- R1-state for B17: WITNESS, for the design exchange; REALISED is not supported. Cascade Live's
  REALISED should become WITNESS until something like o6's missing traces is seen.
- R1-cause: the link "posting design on the maintainer's issue → maintainer engages" gains one
  supporting case (o3 → o4). The link "publishing the benchmark → maintainers use it" gains no
  support yet: one trial, no observed effect.
- o7 is an observation with no explanation: worth one look at the issue page by a person; it is
  not evidence either way until we know what changed.

**5. What this asks of the Lean** (next): observations are records like o1–o7, not rungs; a
rung or a causal link is never observed, only inferred through A and B; absence counts as weak
evidence through A; R1 has a state part and a cause part, both updated from the same records.

### Lean for the re-described R1 (2026-11-25)

mathlib4 `c14/cascade-outcome-type`, three modules, no sorry, standard axioms only:
- `BenefitBelief.lean` (c680593f8a): R1-state as Dirichlet counts over rungs; `belief_ne_point`
  (today's point-mass start is not an R1 belief); `predictRung`; `withRung` / `risk_with_rung`.
- `BenefitFactoredG.lean` (afeb477d36): the rung as a factor of the hidden state;
  `initial_rung_marginal` (G starts from R1, any lane); `one_step_rung` (the benefit moves in
  proportion to the predicted probability of delivery).
- `R1Records.lean` (b11e6d46e0): observations are records read through A; `observeRecord`
  adds the posterior (Da Costa eq. 21); `uninformative_keeps_mean` (agreement that would be seen
  whatever the truth moves nothing but precision); `pinning_record_is_observe` (the old
  rung-seen rule is the special case); R1-cause as Beta counts per causal link,
  `creditLink_theta`; `effect_before_cause_no_credit` (the cookie-jar order).
Next: B17's records o1–o7 as a concrete instance; several benefits at once; then the port.

### Literature check and revision (2026-11-25)

Joe: "we need to find literature sources that validate the lean that we've made". Check:
`~/notes/claude-14/causal/R1-literature-alignment-2026-11-25.md` (Da Costa et al. 2020; Parr,
Pezzulo & Friston 2022). Main divergence: Dirichlet counts are `d`, the prior over a trial's
initial state, not the belief about where a benefit stands now. Revised in
`R1DeepTemporal.lean` (mathlib4 af7b5758ad): R1-state is the slow level of a deep temporal model
(Parr 2022 ch. 7), handed to each click as its empirical prior D; a click's records update it once
by Bayes (`update_cons`: no record counts twice); R1-cause is learnt per source rung, one
Dirichlet per column of B (Da Costa eq. 30, 32). `BenefitBelief` and `R1Records` are marked
superseded in part. Still open from the check: when A is learnt, inference must use
E[log A] (digamma), not log of the mean.

## Wants as sentences (Joe, 2026-11-25)

Joe: "when we write down the wants, the wants are basically statements of what should be true in
the world ... if I want the war machine to run continuously in a loop that's one thing, but I don't
just want that I want that subject to other constraints ... they all have to be true
simultaneously". On the clauses below: "a good beginning ... as we work through this paper, for
example, we can elaborate that, but those all are valid things to say".

Today a mission's wants are its unchecked boxes and completion criteria
(futon2 `aif/mission_hole_wants.clj`), and a want is met when its box is ticked: the author's
claim, not an observation. Here a want is a conjunction of sentences over lexicon entities, all
required to hold in one window; each clause has a source and a verdict (observed /
not-yet-observed / no-channel); the want is met in the first window where every clause is
supported. The conjunction is the effect node of the mission's causal model and what C is over.

**Worked example: the War Machine loop.** In every window of N clicks:
1. every click ends in a selection or a typed stop, none in silence (source: run records);
2. every selection carries its reason and its G (source: the trace);
3. no tie is broken except by G (source: selection records);
4. a stop-the-line halts the loop until it is explained (source: stop records and their
   explanations; channel for explanations to be checked);
5. R1 is no older than the latest change to its inputs (source: entity events and input hashes;
   channel to be built, contract item 5);
6. spend stays within the guard (source: quota records).
To be elaborated as the PLOP paper is reworked. Vocabulary and sources: claude-5's catalogue,
`~/storage/cascade-live/observable-sentences.{json,md}` (in progress).

## Causal reasoning in the machine: first case, the 11-23 tie (2026-11-25)

Joe: "what it doesn't yet really cover is that we haven't looped in the causal diagram prover into
the way the machine works ... how we would bring in causal reasoning into the machine and how and
where that would make sense." Three places: before scoring (glue + d-separation: is the want
causally downstream of the cascade?), inside G (P(want | do(cascade)) as the want modality's B,
edges' θ from R1-cause), after the click (credit per edge; identification says when it cannot be
assigned). First case run with existing DiagramProver code:
`~/notes/claude-14/causal/tie-cascades-causal-check-2026-11-25.md`. The two tied cascades serve
different want clauses and each is d-separated from the other's clause. RETRACTED (Joe, 2026-11-25:
"our cascades are not simple linear chains, and I don't think we need 2 clicks to achieve complex
objectives"): the "two clicks" reading was an artefact of modelling each cascade as one pattern on
a fixed pick. A cascade co-applies several patterns (CascadeCoApplyG: a join, not a chain), so one
click whose cascade joins both patterns on a pick satisfying both guards meets both clauses; the
causal check's question is whether such a pick exists in the field.

## Open research: EFE versus VFE, and composing G over cascades (2026-11-25)

Joe: "We seem to have considerable background research still to do regarding EFE vs Variational FE."
Reading so far: Tull, Kleiner & St Clere Smithe 2023 (indexed in futon2
`holes/labs/wm-contract/refs/README.md`; notes `~/notes/claude-14/causal/tull2023-reading-2026-11-25.md`):
VFE of composite open models is compositional (Thms 45-46); EFE "is not straightforwardly a component
of the generative model" (fn. 9) and no composition result is given for it.

Questions, each to be answered from sources before the machine relies on composed G:
1. What is EFE's relation to VFE? (Millidge, Tschantz & Buckley 2021, "Whence the expected free
   energy?", Neural Computation 33(2), arXiv:2004.08128: EFE is not the free energy of the future;
   proposes FEEF. Also Parr & Friston on generalised free energy; Da Costa 2020 §§ on EFE.)
2. Does G over a glued cascade decompose per pattern, and under what conditions? Our
   `OutcomeModalities.risk_prod` covers only factorised predictions. (Smithe, "Compositional Active
   Inference I/II", arXiv:2109.04461, 2212.12538, and thesis; Tull et al. 2023 §8.)
3. Pearl vs Jeffrey updating for soft (argued) records (Tull et al. §4.2; Jacobs 2019): which update
   R1 uses for an agent's reading.
4. Policies as interventions and EFE as an interventional quantity: is that stated in the literature
   in those terms, and does it bound what d-separation implies for pragmatic value?

### Answers so far (2026-11-25; `~/notes/claude-14/causal/efe-vfe-reading-2026-11-25.md`)
- **Q1.** EFE is not the free energy of the future (Millidge et al. 2021): it is that functional
  minus expected information gain, so its exploration term is a design choice. Parr & Friston 2019's
  generalised free energy obtains the same policy selection from one variational objective, with
  future outcomes as latent states and preferences as their prior.
- **Q2.** No source composes EFE. Two objectives that do compose: generalised free energy (a VFE of
  an augmented model, summed over time; Tull et al. Thms 45-46 and Smithe's additive game losses
  would apply if the augmented models are open models in their sense, to check), and Millidge's
  FEEF (one KL over the joint future; chain rule). Our G has a composition guarantee only in
  `risk_prod`'s factorised case.
- **Q3.** Argued records are updated by Pearl's virtual evidence (Jacobs 2019): reliability as a
  likelihood; commutes, so `update_cons` holds. Jeffrey's rule is for adopting another agent's belief
  wholesale, which "a second reader is not verification" rules out. Item 3's hold rates are first
  reliability estimates.
- **Q4.** Open.
- **Q2 checked (Tull et al. §7.3, §9):** Corollary 38 and Prop. 37 show e^{-G(π)} approximates the
  policy-conditioned model updated by the preferences C taken as a soft observation of future
  outcomes (EFE is bounded above by the surprise of the preferences). The compositionality theorems
  (§9, Thms 45-46) hold for VFE with any soft observation, so they cover that quantity; EFE composes
  only up to Prop. 37's approximation. The composable planning objective for glued cascades is the
  free energy of the future model given C as an observation (generalised free energy's reading).
- **Q3 in Lean:** `R1ArguedRecords.lean` (mathlib4 7c791330a9): a reader with reliability r as
  Pearl virtual evidence; `coin_reader_moves_nothing` (r = 1/2), `perfect_reader_pins` (r = 1),
  `reading_raises_claimed` (r > 1/2). Tull et al. §7.1 also give a third rule (VFE updating), not used.
- **Example in Lean:** `PreferenceSurprise.lean` (mathlib4 25cae6ac5a). The surprise of preferences
  composes over independent parts (`prefSurprise_prod`); on the 11-23 tie as two Boolean want
  clauses, the matched options tie exactly when the clauses are weighted equally
  (`matched_options_tie`, `asymmetric_preference_breaks_tie`) and both beat a mismatched option
  (`matched_beats_mismatched`); control: correlated clauses do not compose
  (`correlated_surprise_ne_sum`).
- **Joins, not chains (Lean):** `PreferenceSurpriseJoin.lean` (mathlib4 29a2d3d5e1). Two patterns
  co-applied in one click, each establishing its own clause, conditionally independent given the
  task state: on a known state the join's surprise is the sum of the patterns' (`join_known_state`);
  a pick satisfying both guards meets both clauses in one click (`join_meets_both_in_one_click`);
  the 11-23 picks satisfy one guard each (`tie_picks_meet_one`); control: an uncertain shared state
  couples the clauses through their common cause and the surprise does not split
  (`uncertain_state_does_not_split`).
- **Uncertain case (Lean):** `PreferenceSurpriseUncertain.lean` (mathlib4 c8374099a5). One clause,
  preference 9/10 on "met": KL risk prefers a pattern that fires nine times in ten over one that
  always fires (0 vs log 10/9), while the surprise of preferences prefers the one that always fires
  (`rankings_disagree`). Read as a distribution, a 9/10 preference asks for the clause to fail one
  time in ten; read as an effect, it asks for the clause to be met. Which one the WM's C means is a
  modelling decision to record before G changes.
- **G′ in Lean (Joe: "develop the lean side fully"):** `WantFreeEnergy.lean` (da25e34581) and
  `WantFreeEnergyBenefit.lean` (e7a0cf1f1c); proposal and open points in
  `~/notes/claude-14/P-planning-objective-2026-11-25.md`.
- **G′ wired (2026-11-25):** futon2 b53f7ec88 (inside compare-at-horizon, both lanes; risk reported, not
  ranked; :g-law :want-free-energy/v1; exact chance and log-bounds enclosure in the certificate),
  ee81aebf4 (pins, hard-want refusal, risk-ranking mutant), 4145d2ed2 (readback runs production
  compare-at-horizon: 41/50 and 9/10 exact; point-prediction agreement with old G, delta −5.6e-17),
  e6f238c1b (report, registry live sites), 1056896c6 (two stale fixtures repaired against deliberate
  Oct-29 commits; reviewed). Reviewed by claude-14 (cascade-coapply-g-test re-run: 19/109 green).
  With θ = 1 the live predictions are points, so G′ ranks exactly as G did until reliabilities are
  learned (R1 port handoffs 2-3).

## Evidence bar (Joe, 2026-11-25): live, live, traversable, used

> I refuse to be drawn into experiments with façades around B17. I need evidence that Cascade Live
> is live and that R1 is live and that they are traversable and used by the WM.

Each item is met only by evidence from the running system, observed after a real change in a real
source. A fixture, a hand-entered record, or one benefit does not meet it.

| # | Claim | Evidence that meets it | State 2026-11-25 17:xxZ |
|---|---|---|---|
| E1 | Cascade Live is live | The :7070 JVM serves the record union; a real source change (a mission closed, a warrant minted, a pinned quote edited) produces a record with no one running a script | NOT MET (2026-11-25 18:50). First source running in the JVM: futon3c.cascade.giraffe-transitions (6f33e5cbc, 84138775b), called by the multi watcher each cycle; on its own it compared real runs 18:05 to 18:33 and found 0 moves among 10 linked items (none in 39 earlier pairs either). No real record yet: met when giraffe-watcher.jsonl has a record pinned to a real run. The JVM does not yet serve the records (no endpoint); missions closed, warrants and pinned docs are not sources yet |
| E2 | R1 is live | The JVM serves R1 for every benefit in the registry, computed in process by futon2.aif.r1-belief from E1's records; after E1's change, the affected benefit's R1 moves and names the record | PARTLY (2026-11-25 19:06 UTC). Served: GET /api/alpha/cascade-live/r1[/:benefit] on :7070, computed in the JVM by futon3c.cascade.live-r1 (e59ca716f, 4890084dc, 2f718985d, de00d26f9) over futon2.aif.r1-three-axes, for all 17 benefits, naming used and unread records, recomputed when a records file changes. B17 now: avail capability 6/7, reach witness 27/31, realised 1/31. NOT yet shown: a benefit moving on a real E1 record (none yet). A is ~/storage/cascade-live/A.edn, every row :placeholder (claude-14's reading); calibration Joe's |
| E3 | Traversable | From Emacs or code-server, against the JVM: benefit → the records that moved it → their source pins, and back from a source or a WM click to the benefits it bears on | PARTLY (2026-11-25). Emacs: emacs/cascade-live.el (M-x cascade-live-r1) reads GET /api/alpha/cascade-live/r1/:benefit and /record/:id from :7070; benefit -> record -> benefits it bears on -> back, checked in a batch Emacs (B17 -> 0e89b5fa -> B17). Not yet: loaded in Joe's Emacs; code-server; from a record to the turn that made it |
| E4 | Used by the WM | At `[:after :selection-world]` in a live stepper click, the belief G starts from is E2's R1; changing R1 changes a G value on the live path | PARTLY (2026-11-25 22:40). Live click run 2026-11-25-f16d14b7 (wm-click-6c2d976f), held at [:after :selection-world]: selection record carries :r1 for all 12 menu picks, all :unlinked, so G equals the point-mass G; chosen M-futonzero-generative, no tie, no r1 refusal. Not shown live: R1 changing G (needs a linked pick). Links: seed.edn :sources covers 10 items; claude-5's full pass (359 open items: 61 registry links, 51 capability + 10 benefit, and 292 typed no-link reasons) sits unaccepted in ~/storage/cascade-live/link-proposals/ACCEPT.md (D1, D2). 9 of this click's 10 checked picks carry a no-link reason there (stale, gated-on-joe, infrastructure) or a capability link only |

Correction to "G′ wired" above: the commits are on futon2 main, but the serving JVM runs the code from
before them. "Wired" meant in the repo, not in the running loop.

Modelling gap E2 depends on. The benefit ladder has three axes, by Joe's ruling of 2026-11-24
(CONTRACT-cascade-live-r1.md, "Joe's answers", change 2: "capability and habit are different axes
... you need the capability before you can have the habit"), and claude-5's licensing code follows
it (`benefit_licensing.py` ORDER L47, check_habit L434, reach L460/L485):
- availability: none < PROMISED < PENDING < CAPABILITY;
- use: HABIT or not, and HABIT requires CAPABILITY (a constraint, not a rung);
- reach: none < WITNESS < REALISED.
The org's single `#+TODO` ladder predates that ruling. (claude-14 first wrote "two axes", then
"corrected" it to the single ladder in b2344bec4, having forgotten the ruling it had itself
recorded; claude-5's E1 report caught it. This paragraph replaces both.) R1's rungs (none,
available, used, witnessed, realised) are claude-14's own and fit none of the axes; every current
licensed reading is PROMISED or PENDING, which R1 cannot hold. R1 must model the three axes with
the constraint (Lean first, then r1-belief) before E2 can cover every benefit.

E1 discovery (claude-5, `~/notes/claude-5/cascade-live/E1-sources-report.md`): 10 of 17 benefits
are licensed (B01 B03 B04 B07 B08 PENDING; B02 B05 B06 B13 B15 PROMISED); 7 have no input records
or fail naming (B09 B10 B11 B12 B14 B16 B17). Only PROMISED and PENDING have live input. Existing
JVM watchers see mission docs and Giraffe freshness; warrant mints have no hook; pinned documents
and hand-written evidence sit outside every watch root. No observable sentence yet covers item
state transitions, warrant mints or staleness, or argued item-serves-benefit links.

Order: E1 (sources emit records; claude-5's licensing rules become channels) with R1 over the three axes
(claude-14: R1 over the three axes, Lean then Clojure); then the JVM service (E1/E2 serving, one namespace, one endpoint);
then E3; then E4 with one stepper click on Joe's go.
