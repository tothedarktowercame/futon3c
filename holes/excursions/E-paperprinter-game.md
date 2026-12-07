# E-paperprinter-game — blueprints for compiling proofs into readable papers

**Status:** PROPOSED; statement written 2026-12-07 by codex-6 at Joe's direction.
No construction step is proved or open. The statement awaits adversarial record
review and Joe's sign-off.

**Operational split:** Claude-16 runs the print shop: finish seats, candidate
admission, integration gates, measurements and blind reads. A separate strategy
process builds and grades the objects in this excursion. It does not merge printer
changes or redirect print-shop seats without a checked strategy result.

## HEAD

Seven of 468 papers are cleared. Page-by-page repair has produced substantial
hole reduction but not an acceptable clear rate. In the APM work, explicit
theorem blueprints replaced ad hoc proving: the dependency graph became the work
surface, seats owned lemmas, and grading was external to authors.

PaperPrinter needs an analogous object, but not another theorem DAG. Lean already
supplies the proof. The game is to compile a typed proof graph into readable
exposition. It combines:

1. a **grammar game** — total sentence productions for recurring typed forms;
2. a **data game** — readings and names required by those productions; and
3. a **reader game** — nonlocal exposition obligations missed by local coverage.

## Scope correction: PaperPrinter is a standardised gloss, not informalisation

PaperPrinter occupies a deliberately easier halfway house. Its input is already
formal, complete and authoritative. It does not have to discover the theorem,
choose a formalisation, repair an informal argument, or decide which mathematical
claim an author intended. It supplies a standard structured gloss of an existing
Lean proof.

The goal is to establish the following checked transduction:

```text
typed proof occurrence
  -> Emit(production-id, presentation nodes)
   | Elide(typed justification)
   | Gap(typed missing production or data obligation)
```

The micro-pilot must define the input occurrence unit and prove reconciliation:
every enumerated occurrence receives one auditable disposition. It must not infer
this from the fact that each existing room row has one outcome. Emitted nodes are
required to retain proof anchors and production ids; elisions require typed
justifications; missing lexicalisations become explicit data obligations. These
are proposed compiler-totality and preservation obligations, not properties of
the present system.

Any machine-readable presentation trace must survive its real consumer. A grammar
model or production table cannot certify its own serialisation. MP-A therefore
parses its JSON/TSV artifacts with the standard parser and compares the resulting
typed records, independent of layout; generator inputs may not contain cached
serialized output which could make the check a copy. LaTeX compilation and a
blind read remain separate checks of the prose. The pilot does **not** invent a
new gloss language or semantic prose parser.

This explains both why the problem should be tractable and why it has not been
trivial in practice. Lean proof terms contain elaboration artefacts, generated
lemmas, transports, implicit arguments and procedure certificates which do not
correspond one-for-one with expository steps. Several proof nodes may contract to
one sentence; one proof node may need statement and discourse context; formal
correctness alone does not choose a readable canonical presentation. These are
finite production, ownership and normalisation problems. They do not justify an
unbounded page-by-page campaign.

LLMs may propose the gloss, sentence schema or missing reading, just as they
propose proof steps. The machine acceptance condition is stronger than “an LLM
can explain this proof”: the same typed form must be treated consistently across
the corpus, every omission must be justified, every sentence must remain linked
to the proof, and recurring reader failures must become checks. Hazel supplies
the formal vocabulary and executable accounting for that contract.

### Relation to InkUp

InkUp is the genuinely harder problem. It begins with an informal or expository
layer that is not authoritative, complete or uniquely formalised. It must infer
claims and intentions, recover omitted warrants, align informal moves with formal
objects, distinguish error from harmless exposition, and sometimes construct a
formalisation or a better exposition that neither input already contains. Its
relation is bidirectional and abductive:

```text
informal/expository mathematics <-> claims, warrants and reasoning graph
                                  <-> formal statements and proofs
```

PaperPrinter supplies a controlled formal-to-gloss substrate on which InkUp can
later work. Success here means a total, traceable and readable normalisation of
formal proofs. It does not constitute a solution to informal mathematics, and the
strategy must not import InkUp's open-ended difficulty as an excuse for low
PaperPrinter throughput.

PaperPrinter reconstructs the **expository** scaffold warranted by the formal
proof: what was claimed, which fact supports which step, and which intermediate
relation helps a reader follow it. It does not claim to reconstruct the
**exploratory process** by which a mathematician found the proof—motivation,
analogy, failed attempts or strategic discovery—because those signals are absent
from the Lean term. InkUp may later align both kinds of informal evidence with
formal objects and subgoals. The distinction prevents a standard gloss from
inventing mathematical psychology while preserving a path to the richer problem.

### Consequence for the blueprint

The PaperPrinter blueprint should be generated, not hand-authored: the
total-production matrix is the compiler specification, and each page blueprint
is its proof-to-presentation trace. Agents use theorem-proving strengths to fill
typed production obligations and discharge preservation/totality checks. The
micro-pilot is asking whether this finite compiler view is correct; it is not
asking agents to solve informalisation.

## STATEMENT to be signed before construction

### Qualification theorem (bounded and empirical)

On a fixed, manifested corpus **C**, let **Occurrence** be the explicitly
enumerated input unit and **Disposition** its Emit/Elide/Gap record. Let **F** be
a typed exposition-form algebra extracted from Hazel rows, **D** a generated set of reading obligations, and
**B(p)** the exposition blueprint of page `p`. Let **T(f)** mean form `f` has a
checked total-production contract. Let **Clear(p)** mean zero holes, zero measured
flags, zero unmeasured flags, no declared `sorry`, and an independent blind-read
PASS. Let **Cost** include Agency seat wall-time and recorded failures/retries.
Tokens and CPU time are reported only where reliable per-job records exist; they
are not qualification denominators in this micro-pilot.

The strategy layer is *qualified*—not universally proved correct—only when an
independent grader establishes all of these on records fixed before the trial:

1. Every blocker in every `B(p)` is attributed to **F**, **D**, or an explicit
   unclassified/reader obligation. Nothing is silently outside the game.
2. Every claimed `T(f)` is total on **C**: each matching typed instance emits a
   readable typed sentence or explicit readable fallback, never a silent hole;
   planted counterexamples still fail; and its structured serialisation reparses
   to the same typed presentation objects under **RoundTrip**.
3. Data entries count only when consumed by a checked form contract.
4. No unclaimed hole/flag regression occurs, cleared controls remain unchanged
   where required, and stratified blind reads accept the new prose.
5. In a three-form trial, three forms become total and at least six pages not
   already at zero blockers clear within three days. In a later nine-form trial,
   at least 35 of the 50 pages predicted before dispatch clear within seven days.
6. Net clears per 100 Agency seat-hours exceed the fixed page-finishing
   comparison policy; failed and retried work is included.

Failure of clause 5 or 6 falsifies the present granularity or strategy. It is not
reported as progress. Refine **F** or reject the blueprint approach.

## Named terms and required records

The adversarial statement reader must check every row. Prose does not supply a
term.

| Term | Meaning | Required machine record before sign-off |
|---|---|---|
| **C** | frozen evaluation corpus and tips | completed immutable run manifest, list, ruler hashes and content hash |
| **Occurrence** | input unit whose coverage is claimed | enumerator version, stable id, source proof/walk anchor and reconciliation totals |
| **Disposition** | exactly one Emit/Elide/Gap result for an occurrence | occurrence id, disposition, production or typed justification/gap, proof anchor |
| **Preservation** | properties a production must retain | checked meaning/identity, binder scope, dependencies, citations and order fields |
| **F** | typed form algebra | generated form table including every unclassified row; “24” is provisional |
| **D** | reading/name obligations | generated table keyed by typed head/signature and consuming forms |
| **B(p)** | page exposition DAG | nodes/edges joining Lean steps, sentences, Hazel rows, flags and reader obligations |
| **T(f)** | total-production certificate | predicate, production/fallback, good/bad cases, coverage and independent result |
| **Clear(p)** | terminal predicate | retained room/flags, `goal_table.py` input and blind-read record |
| **Cost** | scoped pilot resource use | Agency job, start/finish seat-time, retries/failures and gate/read time; reliable tokens/CPU reported but not required |
| **RoundTrip** | independent parse/comparison of MP-A machine artifacts | standard JSON/TSV parser and typed comparator version, source-free generator inputs, result and counterexamples |
| comparison policy | four finish seats on nearest pages | immutable baseline window and enumerated jobs |
| prediction set | pages/forms claimed before trial | append-only record timestamped before dispatch |
| independent grader | non-author process | identity, command, artifacts, verdict and immutable failure log |

R5 is incomplete, so it cannot yet supply **C**. The 40-key audit at
`~/storage/paperprinter-pilot/GAME-sample.tsv` found 34 FORM and 6 DATA cases;
transport had no single-page `(class, head)` keys. This motivates **F** but does
not establish its completeness.

## Blueprint objects

### Total-production matrix

One versioned row per form, split only when a counterexample proves it too coarse:

```text
form-id; typed predicate; required recorder fields; sentence/fallback;
ownership rule; reading dependencies; good cases; planted bad cases;
matching and unclassified places/pages; author; grader; verdict; cost; clears
```

This is the lemma-inventory analogue. One form seat owns one row end-to-end. A
page/head ticket may provide a counterexample but is not a strategy unit unless it
changes a contract.

### Page exposition blueprint

`B(p)` is a DAG of printed claims, proof steps, cited premises, equation
transports, procedure certificates, statement assumptions, definitions, and
reader obligations. Edges record semantic dependence and discourse order. Every
blocker points to a matrix row, data obligation, or explicit unclassified node.
This is the theorem-blueprint analogue consumed by finish seats.

### Generated data ledger

Missing readings are generated from matrix dependencies, grouped by typed
signature/family, checked in bulk, and credited only through a consuming total
form. They are not discovered as individual page tickets.

### Reader-obligation ledger

Every blind-read failure becomes an append-only typed obligation: statement
assumption loss, black-box theorem, unlinked fact, unexplained discourse opening,
definition error, cross-sentence repetition, or a new explicit class. Recurring
classes become machine checks. Blind reading remains the independent audit.

## Agency micro-pilot

The micro-pilot tests the strategy layer before it is allowed to reorganise the
print shop. Every process is an Agency job with a recorded caller, job id, start,
finish, token use, retries and result. Root sub-agents are not part of the method.

### Operator timebox amendment — three-hour priority sprint

Joe, 2026-12-07: three days is too slow. The following three-hour sprint
supersedes MP-A/MP-B as the active pilot. The longer phases below remain the
discarded first design for provenance; they do not control current work.

The sprint runs in parallel with Claude-16's print shop. It is a record-supply and
strategy test, not a claim that the unsigned qualification theorem is proved.
Use the completed, manifested `C-base1207b-core20` run as **C3h**; do not wait for
R5. Copy the exact ruler artifacts named by its manifest into the sprint artifact
directory and hash them, so host-path mutation cannot change the evidence.

**0:00–0:20 — freeze.** Verify the end-manifest content hash; select 12 valid,
non-cleared pages from C3h by blocker bands with a recorded deterministic script;
write the sprint clock, Agency ids, base/ruler hashes and selection to
`paperprinter-game/sprint-3h/manifest.json`.

**0:20–1:20 — construct the minimal blueprint.** Generate only what is needed for
the 12 pages: `occurrences.tsv`, `dispositions.tsv`, `forms.tsv`,
`data-obligations.tsv`, `pages/*.json`, and `unreconciled.tsv`. Existing room rows
are dispositions, not assumed coverage. The occurrence enumerator and
reconciliation report must expose every mismatch between proof-walk nodes,
presentation steps, room rows and flags.

**1:20–2:10 — derive strategy.** Rank forms by counterfactual marginal clears on
the 12 pages, with flags and `sorry` included. Predeclare the top three form
contracts, affected pages/places, data dependencies and expected clears. Sample
two instances and one near-miss per form against source records. No printer change
is made in this phase.

**2:10–2:45 — independent challenge.** A non-author Agency reviewer reparses the
JSON/TSV artifacts, reconciles totals, checks sampled edges and tries to falsify
the top-three predictions. Every disagreement goes to `FAILURES.tsv`; no row is
deleted or repaired invisibly.

**2:45–3:00 — decision.** Publish one of three machine-checkable verdicts:

- **PARALLEL:** artifacts reproduce, all blockers are represented or explicitly
  unreconciled, and at least one form has a defensible cross-page clear prediction;
  immediately allocate a bounded strategy/form lane alongside the print shop.
- **SUPERSEDE-CANDIDATE:** additionally, a subsequent separately clocked
  implementation round demonstrates a higher net-clear rate than finish seats;
  bring the evidence to Joe before changing Claude-16's remit. The three-hour
  representation sprint alone cannot issue this verdict.
- **STOP/REFINE:** reconciliation or prediction fails; keep Claude-16's finish
  process and report exactly which proposed strategy object was false.

**Three-hour PASS:** finish by the recorded deadline with a reproducible manifest,
all six generated artifact classes, reconciliation totals, three predeclared form
predictions, an independent challenge report, complete Agency seat-time, and a
PARALLEL or STOP/REFINE verdict. Clear count is not a PASS condition for this
record-supply sprint; it becomes the next implementation round's criterion.

**Input amendment after clock start (18:30 UTC):** Claude-16 supplied
`~/storage/paperprinter-pilot/FINISH-WINDOW-claude16.tsv` and
`~/notes/claude-16/pilot/blind-defects.tsv`. The finish window brought nine pages
to zero measured blockers, but 0/6 completed blind reads passed and no page
cleared. The blind ledger contains recurring reader-defect forms not represented
by the current ruler. The sprint must ingest those as reader obligations. If C3h
lacks the proof records or immutable ruler copies required for occurrence
reconciliation, it must return STOP/REFINE rather than combine C3h with current
host artifacts or R5 data from another ruler.

### Scope fence

This is a three-day strategy test, not a platform programme. It may add small
generators, immutable manifests, typed JSON/TSV schemas and checks local to
`paperprinter-game/`. It may not build a new prose parser, user interface,
database, agent platform, foundation model, general InkUp system, or replacement
printer. It does not repair Agency token accounting. Missing reliable token/CPU
data is reported as missing; the qualification denominator is Agency seat-time.
Any requirement that needs one of these excluded systems falsifies or scopes the
micro-pilot instead of expanding it.

### MP-A — can the blueprint be constructed? (maximum 8 wall-clock hours)

After ⟨1⟩0 and ⟨1⟩1 pass, choose 12 non-cleared pages from **C** by a rule fixed
before inspecting their forms:

- four with the fewest blockers above zero;
- four nearest the median blocker count; and
- four from the highest blocker quartile;

with lexicographic page id as the tie-break. Save the list and selection script in
the pilot manifest. This prevents a hand-picked easy sample.

One Agency strategy-builder job generates, without printer edits:

1. `pages/<page>.json` for all 12 pages;
2. `forms.tsv`, including explicit unclassified instances;
3. `data-obligations.tsv`, with the consuming form for each entry;
4. `reader-obligations.tsv`; and
5. a ranked prediction of the three forms with greatest **marginal predicted
   clears**, not greatest row count.

An independent Agency grader reruns the generator and checks byte identity,
reconciliation to every hole and flag in the manifest, and source evidence for
every edge. It samples two instances and one near-miss per proposed form. MP-A
passes only if all blockers are accounted for, regeneration is byte-identical,
and the grader finds no unsupported edge. Missing/unclassifiable instances are
allowed only as explicit nodes; they cannot disappear from totals.

**MP-A records:** `micro-pilot/manifest.json`, `pages/`, `forms.tsv`,
`data-obligations.tsv`, `reader-obligations.tsv`, `predictions.tsv`, Agency job
ids, complete costs, grader report and append-only `FAILURES.tsv`.

### MP-B — does the blueprint cause clears? (maximum 72 wall-clock hours)

MP-B opens only after MP-A passes. Before dispatch, freeze three form contracts,
their predicted affected places/pages, and their predicted clears. Use three
Agency author jobs, one per form. The authors may add bulk reading data demanded
by their form, but may not take page/head tickets outside it. Each returns a
candidate, good cases, planted bad cases, complete costs, and an affected-page
delta. They do not grade themselves.

An independent Agency grader evaluates candidates individually and together on
the frozen 12 pages plus all currently cleared controls. Claude-16's print shop
continues normally, but MP-B candidates remain on an isolated branch until this
verdict; overlapping print-shop changes are recorded and the affected comparison
is rerun from the frozen base. Blind readers receive stratified changed sentences
without form/author labels.

**MP-B PASS requires all of:**

- all three contracts are total on the manifested matching instances;
- no unclaimed hole/flag regression and no cleared-control regression;
- blind readers accept at least 90% of sampled changed sentences, with every
  rejection entered in the reader-obligation ledger;
- at least six pages that were not already at zero blockers satisfy **Clear**;
- actual cleared pages are at least 70% of the predeclared prediction; and
- net clears per 100 Agency seat-hours beat the frozen finish-seat rate. Costs
  include MP-A, failed candidates, grading and retries; reliable tokens are
  reported separately without imputation.

If MP-A fails, repair the representation before authoring forms. If MP-B fails,
do not scale to nine forms: append the failed clause, refine **F** if the evidence
supports a split, or reject the blueprint strategy. A large hole reduction cannot
substitute for any PASS condition.

### Micro-pilot separation from production

Claude-16 retains the print shop and its current finish work. The Agency strategy
process advises direction and supplies checked artifacts; it does not take over
Claude-16's merges, seats or queue. A successful MP-B result is brought to Joe and
Claude-16 as strategic evidence, not silently installed as a new operating rule.

## First adversarial review — NOT SIGNABLE

Claude-6 reviewed document hash
`817a9bb61b5a47a3c9fe669a074e93ddbfda103460067be67c4e0ab0abb4793f`
in Agency job `invoke-1796666868068-47814-2df192de`. Full audit:
`~/storage/paperprinter-game/statement-review-claude6.md` (sha256
`dcdf44496341f7995fcde46b14a37e75b36af03ded6ba425262196894862fbd0`).

Review 1 first examined the old hash, then Agency correction job
`invoke-1796667277022-47828-ae4b385b` reviewed hash `75e2f617…`. It found the new
scope distinction unobjectionable but rejected the present-tense totality claim.
The current document scopes and rewrites that claim; it has not been reviewed.
Verdict remains **NOT SIGNABLE**.

Evidence found:

- none of the ten reviewed named terms was fully supplied;
- **C**, **Clear(p)** and the grader were partial;
- **Cost** and predictions were partial to effectively unsupplied;
- **F**, **D**, **B(p)**, **T(f)** and the comparison policy were unsupplied;
- R5 was incomplete and had no defined join with its slow-page run;
- token usage existed for only 94/1024 listed Agency jobs; Claude usage was
  almost entirely null and Codex usage was session-cumulative, not per-job;
- CPU time, retries, gate/read duration and immutable per-job histories were not
  supplied;
- `Clear(p)` omitted the no-`sorry` condition enforced by `goal_table.py`;
- no frozen finish-seat comparison window existed;
- the mutable, untracked `ops/` ledgers enforced append-only history only by
  convention; and
- blocker, claim set, reader sample, agent-hours, trial clock, near-miss and
  reader-obligation records were used but absent from the named-term table.
- the room trichotomy applied exactly once per room row, but no record defined an
  input occurrence or reconciled room rows with proof-walk nodes; 336/337 sampled
  pages had fewer rows than nodes, and 54 measured pages had no dispositions;
- no printer record carried a production id, flags lay outside the disposition
  model, and some elisions used hand-recorded facts.

Before a second sign-off review, the statement or records must: choose a completed
manifested **C** and store ruler copies; define the missing record types; make
costs computable without fictional token precision; require a proof without
`sorry` in **Clear(p)**; freeze one comparison window; and version or hash-chain
the ledgers with grader identity and commands. The second review must name the
current document hash and also judge **RoundTrip**.

## Structured construction proof

A step is **PROVED** only when its CHECK runs and the exact command, tip, output
hash and record path are appended beneath it. “Implemented”, “merged”, “green” or
“written” are not proof states. Steps advance in order; machines may run in
parallel, but their results cannot prove a later step early.

### ⟨1⟩0 — sign the statement

**CHECK:** an adversarial reader verifies every named term above against a real
record, reports missing fields, and signs this exact document hash; Joe then signs
or scopes the statement.

**Record:** `paperprinter-game/statement-signoff.tsv`.

**Status:** NOT SIGNABLE at review 1; no sign-off exists. Review 1 covered hashes
`817a9bb6…` and `75e2f617…`; the present corrections and scope fence are
unreviewed.

### ⟨1⟩1 — freeze evaluation and comparison records

**CHECK:** validate immutable manifests for **C**, baseline, ruler, predictions
and complete costs; reject mixed tips or rulers.

**Record:** `paperprinter-game/evaluation-manifest.json` plus CHECK log.

### ⟨1⟩2 — extract **F**, **D**, and every `B(p)`

**CHECK:** regenerate twice byte-identically; every H row and flag joins exactly
one blueprint or explicit unclassified node; totals reconcile with **C**.

**Record:** `forms.tsv`, `data-obligations.tsv`, `pages/*.json`, reconciliation
report and CHECK log.

### ⟨1⟩3 — adversarially review the form algebra

**CHECK:** sample every form and unclassified stratum. The reviewer may split
forms but cannot discard instances.

**Record:** `form-review.tsv`, revised algebra hash and CHECK log.

### ⟨1⟩4 — build scheduler and independent grader

**CHECK:** planted fixtures prove predictions precede dispatch, authors cannot
self-grade, and regressions, missing costs, missing reads and drift force FAIL.

**Record:** tests, fixture outputs, grader version and CHECK log.

### ⟨1⟩5 — three-form qualification trial

**CHECK:** evaluate clauses 1–6 at the predeclared end time. Never substitute
holes removed for clears.

**Record:** immutable trial manifest, evidence, complete costs,
predicted-versus-actual table and CHECK log.

### ⟨1⟩6 — nine-form scale trial or refusal

**CHECK:** only after ⟨1⟩5 passes; evaluate the predeclared 50-page set and
35-clear/7-day threshold with the same terminal predicate and costs.

**Record:** immutable scale-trial result and CHECK log.

## Roles after sign-off

- **Print shop (Claude-16):** four finish seats, admissions, merges, gates and
  blind reads. It continues independently of construction-proof step order.
- **Strategy process:** form extraction, page blueprints, predictions, cost model
  and comparisons. It cannot self-certify productions.
- **Form builders:** one seat per open matrix row after ⟨1⟩4.
- **Data builders:** bulk reading families named by matrix dependencies.
- **Independent grader:** holds no authoring branch and owns the FAILURES log.
- **Joe:** statement/scope sign-off and changes to the terminal objective.

## Efficiency record

For every operation record Agency start/finish time, retries, failed gates,
blind-read failures, affected places/pages and net clears. Record input/output
tokens and CPU time only when reliable per-job fields exist; never impute them.
Score net clears per 100 Agency seat-hours over a fixed window, publishing
numerator and denominator. Activity, rows removed and table size are not
efficiency evidence.

## FAILURES — append only

Repairs cite failures; they never replace or delete them.

| UTC | Step | Failure | Consequence / scope | Evidence |
|---|---|---|---|---|
| 2026-12-07 | statement | R5 is incomplete; “24 forms” is not a frozen universe | Treat the form count as hypothesis; ⟨1⟩1 selects a completed corpus | `GAME-codex6.md`, `GAME-sample.tsv` |
| 2026-12-07 | statement | Transport had no singleton `(class, head)` key and was absent from the sample | The 34/6 result cannot estimate transport; include it in ⟨1⟩3 | `GAME-sample.tsv` |
| 2026-12-07 | prior process | Gate 1207k passed but blind delta read rejected 9/21 changed lines | Holes/flags are insufficient; reader obligations belong in `B(p)` | `gates.tsv`, Claude-16 process notes |
| 2026-12-07 | orchestration | A root sub-agent was started for statement review, contrary to Joe's preference for Agency traceability; it was interrupted before producing an artifact | No review finding is claimed; all future strategy/review jobs use Agency ids and recorded handoffs | codex-6 collaboration interruption; review artifact absent |
| 2026-12-07 | ⟨1⟩0 review 1 | No named term fully supplied; costs, clear predicate, baseline and ledger provenance prevent computation of the qualification clauses | Statement is NOT SIGNABLE; repair records/definitions and commission a new-hash Agency review | `statement-review-claude6.md`, job 47814 |
| 2026-12-07 | statement | The proposed structured gloss had no real-parser round-trip check | Add unsupplied **RoundTrip** term; grammar models remain hypotheses until the actual parser and typed comparator fail to falsify them | `parsing/check-output-with-the-real-parser` |
| 2026-12-07 | ⟨1⟩0 correction | Review of hash `75e2f617…` found “every input occurrence receives one disposition” asserted without an occurrence definition or reconciliation; 336/337 pages had fewer rows than walk nodes | Rewrite it as the theorem to establish; add **Occurrence**, **Disposition**, and **Preservation** records | Agency correction 47828, updated review §0 |
| 2026-12-07 | scope | A new semantic gloss parser and complete token-metering repair would expand the three-day strategy pilot into platform work | Fence out parser/UI/database/model/Agency-platform work; use standard JSON/TSV parsers, existing LaTeX/blind checks, and seat-time qualification | `problems/ai4ci-scope-can-outgrow-six-month-pilot` |
| 2026-12-07 | sprint input | Finish seats produced nine zero-blocker pages but 0/6 blind reads passed; C3h lacks per-page proof records and its live ruler paths changed | Treat reader defects as first-class obligations; forbid mixed-ruler reconstruction; STOP/REFINE if C3h cannot support occurrence reconciliation | `FINISH-WINDOW-claude16.tsv`, `blind-defects.tsv`, sprint job 47862 |

## FALSIFIED / SCOPE clauses

Append dated amendments here. Never silently weaken the theorem or rewrite old
failures. Each amendment lists which proved steps remain valid.

## Related artifacts

- `~/storage/paperprinter-pilot/GAME-codex6.md` — initial assessment.
- `~/storage/paperprinter-pilot/GAME-sample.tsv` — 40 audited singleton keys.
- `~/storage/paperprinter-pilot/STRATEGY-codex6.md` — operating proposal.
- `~/storage/paperprinter-corpus/runs/R5-2c375a1/` — incomplete, not yet **C**.
- `~/storage/paperprinter-corpus/ops/gates.tsv` — integration-gate history.
- `E-paperprinter-cleanup` (futon4) — printer implementation excursion.
