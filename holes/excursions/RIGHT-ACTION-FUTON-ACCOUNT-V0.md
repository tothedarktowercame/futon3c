# A working Account(FUTON)

**2026-12-19 · first transfer from the uptake queue.** This is a sparse, hand-assembled account of the current FUTON deployment under the [Right Action judgment](RIGHT-ACTION-TYPE-THEORY-V0.md#2-one-judgment-shape). It contains source readings, historical witnesses, and an operator report, each labelled. The [machine-readable ledger and Hazel CI gate](right-action-combiners/futon-account/README.md) check admission and discharge rules for this slice (`make check-futon-account`), not the prose itself, whole-stack conformance, or whether the deployment is right. Rows remain in the [uptake queue](RIGHT-ACTION-UPTAKE-QUEUE-V0.md) for the next observation.

```text
Γ ; what can this feature support here, and under what conditions?
  ⊢ FUTON ⇒ Account(FUTON) ▹ residuals
```

Here `Γ` is the cited evidence for each entry, scoped to the revision, recorded occurrence, or report it describes. The deployment, a fixture against it, and one historical outing are not interchangeable subjects. `Qnn` refers to the corresponding queue row. The IDs below name residuals within this draft, not program holes or ledger entries.

## Q01 / Q04 · Inbox Zero and recoverability

**Question:** what does the current hygiene route observe, and does that route preserve maintainers' work when a disk is lost?

- **Arthur — source:** [`futon-sync check-clean`](../../../futon0/scripts/futon-sync.clj) uses checkout status, age and an upstream comparison for a hygiene verdict. The [Inbox Zero contract](../../../futon0/README-inbox-zero.md) distinguishes clean checkout policy from ignored data that needs separate backup. This is a source-level account of the gate, not a restore path.
- **Cybersyn / Simondon — reported, not diagnosed:** the operator reports Inbox Zero is effectively built dark and recalls six repair attempts. No representative intake → responsible seat → disposition trace has been established in this account. That leaves recurring use and the escalation join open without asserting that no scheduled gate runs.
- **BenefitHarm — proposed only:** recovering exact covered work and reducing recurring repair are distinct possible gains for Joe and maintainers. No recovery window or net time gain is witnessed here.
- **Residuals:** `IZ-route` (find one ordinary disposition and its actual route); `IZ-restore` (find an independently restorable covered snapshot and state the window); `IZ-effort` (compare total maintainer effort with the actual alternative). A green gate cannot discharge `IZ-restore`.

## Q02 · Test registry and review

**Question:** did a review actually rely on a valid warrant, and what did that buy the reviewer?

- **Arthur — source and retained control:** [proof-before-credit](RIGHT-ACTION-PROOF-BEFORE-CREDIT-SPEC-V0.md) distinguishes currency from warrant; a current failing record is not a warrant.
- **AIF — one historical episode, not registry uptake:** the independent R-K4 review recorded in the same slice found defects. It did not run through the registry. Credit that review on its own terms; do not count it as registry-mediated selection or assurance.
- **BenefitHarm — open:** no comparative reviewer-effort or error outcome established here. `TR-use` needs one eligible handoff tied to what the reviewer actually checked or used instead; `TR-effect` needs a holder-specific outcome against the ordinary comparison route.

## Q03 · Hazel rooms as an operator surface

**Question:** does a room help an actual participant locate an actionable gap?

- **Arthur — implemented examples:** the [implementation crosswalk](RIGHT-ACTION-HAZEL-CROSSWALK-V0.md) distinguishes a type probe, a checked fixture returning evidence residuals, and projections of outside receipts. The kind of evidence each can produce is not interchangeable.
- **Illich / AIF — open:** `HZ-access` asks whether a reviewer can find and use the room for the relevant revision and understand or decline its proposed action. `HZ-use` asks which actual choice, if any, changed as a result. An analyzed fixture is not evidence of either.
- **BenefitHarm — open:** `HZ-effect` asks whether finding and addressing a real gap takes less effort or avoids rework, without attributing an independent plumbing repair to Hazel.

## Q11 / Q18 · War Machine and “runs overnight”

**Question:** what is already demonstrated, and what remains to qualify an overnight workload on a named deployment?

- **Arthur / AIF — historical witness:** the [first outing](../missions/M-war-machine-first-outing.md) records unattended work across turns on a real queue, with agent decisions and earned discharges. This warrants an account of that occurrence, not current overnight performance.
- **Cybersyn / Simondon — distinct standing:** the crosswalk's pinned WM holder result accounts for alignment and named residuals; it is not runtime readiness. `WM-overnight` needs a stated deployment, expected workload and run window, results and deliberate holds, missing work, and any human intervention. A heartbeat does not fill it.
- **Ostrom / BenefitHarm — open where material:** `WM-authority` asks who can revise or stop the action in the deployed loop; the existence of a review surface does not identify the actual authority for that action. `WM-effect` asks what the unattended work buys the holder after oversight, recovery and upkeep. Neither follows from completing the first outing.

## Q19 · REPL Circus

**Question:** what makes a turn, its readings, and a priority result into one inspectable composition rather than a set of adjacent displays?

**Arthur — composition at the interfaces.** This is not a serial claim that every animal calls the next one. [The mission](../missions/M-repl-circus.md) separates recorded human acts from derived graph relations. The [`turn-gcc` and `chain-record` readers](../../src/futon3c/circus/chain_record.clj) then assemble these parts without a write port:

| Part | What it supplies to the next reader | What the handoff does not imply |
| --- | --- | --- |
| REPL turn store | A named turn, session/mission identity, and a reference to the original evidence | No animal's interpretation is thereby an operator statement. |
| Derived GCC readings and focus/mention relations | Typed links back to the turn and to item IDs; the turn projection carries present/absent output | A mentioned or focused item is not necessarily ranked. |
| Giraffe run | A pinned manifest, a focus version and priority rows; the chain joins relation IDs to manifest pins and items to their rank or `not-ranked` | A valid turn projection does not verify a Giraffe run. The lighter `turn-gcc` reader does not even load it. |
| QA/readback | The [read-only Circus adapter](../../src/futon3c/circus/routes.clj) exposes the assembled record; the mission records a Mojira readback for one named turn | A reachable view does not show that corrections routinely reach its reader. |

**AIF — assurance.** [`connection-for`](../../src/futon3c/xiang/ma_occurrence.clj) distinguishes a session start, an absent or pending predecessor, and an immediate predecessor linked by its verdict digest. An unfinished verdict does not license skipping back to an older one. This is a source claim, not a fresh run.

**Cybersyn — channel.** The mission's closing record names `turn-Ug5qdo`: one turn was traced to Giraffe top items, certified in Lean, and read in Mojira. Preserve that historical witness and the [in-practice follow-on](E-circus-in-practice.md) question about whether a correction reaches the reader. **BenefitHarm — counterfactual:** comparative value to an operator is open: the witness establishes trace and readback, not that this route reduces effort or improves a choice.

**Residuals:** `RC-run-join` (exact pins and disposition for a fresh real turn and named run); `RC-correction` (a revised reading reaches the downstream operator view); `RC-effect` (comparative outcome or effort in an ordinary task).

## Q20 · Proposed Circus overdue view

**Question:** what would the account need before claiming the per-turn stage/overdue view works? The [follow-on](E-circus-in-practice.md) specifies the Claude/Codex Emacs population and targets (saved in 2 min, animals 15 min, graph 30 min, Giraffe priorities 6 h) and carries a per-turn stage table and overdue report as work to take up. **Cybersyn — escalation:** this is a proposed diagnostic view with thresholds, not an assertion of current coverage or throughput. **Arthur — compatibility:** check the existing turn, absence and run receipts as candidate inputs before adding another event stream. The [existing Circus QA code](../../src/futon3c/circus/qa.clj) already explains where an item dropped out of one Giraffe run; a per-turn timing claim asks a different question.

**Residuals:** `RC-stage-receipts` (identify evidence and time basis for each stage on one eligible turn); `RC-overdue` (show the view can distinguish overdue from a declared absence, a pending predecessor, and unknown coverage, without paging on a missing observation alone). Current implementation status was not established by this transfer.

## 🍔 — an account viewed at its boundary

At overview scale, show a **🍔** for a complex account whose internals are folded away. It is not an untyped `Anything` and not a claim that the subject is absent. It preserves a stable subject, the question and its interface (what comes in and what can be asked for), the authority for the answer, a sourced statement already warranted, and the material residuals. Opening it reveals the labelled judgments. Use the [existing specification-authority room and crosswalk](RIGHT-ACTION-HAZEL-CROSSWALK-V0.md#specification-seam-authority-theory-and-benefit) for the layer boundary rather than inventing a new authority for the icon.

| Folded account | What can already appear on its face | What remains open without importing another layer's answer |
| --- | --- | --- |
| 🍔 **War Machine** | The first outing demonstrated driving a real queue across turns. Lean owns the WM specification. | Which obligations does the particular build meet, and which operational regimes have an independent witness? |
| 🍔 **FUTON** | A stack with identifiable services, handoffs, and claims scoped to evidence. JVM invariant records own the FUTON claims they check; a room can project them. | Which connections are routinely used, and what does that yield for the people who run or maintain it? WM conformance does not answer those questions for the whole stack. |
| 🍔 **Triangle Cubed** | An adoption use case with recorded intent, not a demonstrated deployment. Participant-recognised contracts, not a FUTON model, would own the local commitments. | What would participants agree to, decline, or revise, and what would an actual deployment show? Intent is neither a contract nor an outcome. |

**Different kinds of evidence can fill out the three faces.** For WM, a bounded literature claim is already available: the Lean specification is aligned to **named parts** of the AIF literature through the [equation registry](../../../futon2/holes/labs/wm-contract/aif-equations.edn), which records citations, Lean bindings and local specialisations. That is not blanket literature conformance or runtime alignment. Arthur can then ask which specified components actually fit together in a click; Simondon can ask what recurrent practice and maintenance make that composition work. Neither answer is entailed by the AIF alignment.

For TC, **“Mondragón-inspired incubation for employee-owned software ventures”** can name a FUTON-side comparison to investigate, not a self-description or a governance verdict. The research model records adoption intent and asks about an incubator for employee-owned startups and nonprofits. It does not establish member decision rights, education, pooled capital, or federation in practice, and its limited records do not establish that nothing exists elsewhere. For FUTON, start with the source and evidence already in the queue (running interfaces, recorded handoffs, revisions, invariants, and observed or missing consumption); no stack-wide Lean specification is a prerequisite for a bounded reading of those facts.

In Hazel, an actual `¿` is appropriate when a composition expects a typed value that hasn't been supplied. A 🍔 can instead be a complete **record about an incomplete account**: the residuals remain explicit data, so an honest package can pass admission CI without a language hole. The three displays can have the same shape without being substitutable for one another. What crosses from one package to the next must do so through an explicit, checked bridge.

## Non-claims: a view of what an account still needs

This is a projection over existing rooms, mission records and proposals, not a second backlog. Record the **standing of the source**, the **judgment wanted**, the **missing input**, and **who or what could supply it**. “Needs Ostrom” names a material question, not a requirement to implement an Ostrom module or a finding that the group has failed it.

| Source standing | Example of a typed non-claim | What would let the question proceed |
| --- | --- | --- |
| **Specified and checked in part — WM** | Cascade Live's [No Self-Certification row](https://zone.hyperreal.enterprises/wip/cascade-live.html#wm-hazel-room-wm-r9-row-room-hz) records 18/18 value-check cases agreeing, but leaves click reachability, the Arxana record and certificate line missing in that projection. The value check does not prove the ordinary click reaches the guard. | A scoped click trace reaching the named guard, plus the separately required record/certificate. Reuse the row's existing requirements; don't create another WM checker. |
| **Mission or worked design — FUTON** | [M-cascade-live-causal](../missions/M-cascade-live-causal.md), in its November worked case, names a particular non-claim: the B17 case records a witness, not realised benefit, with a maintainer rerun still missing in that worked case. A mission gives an intended transformation and can supply a question; its existence does not supply the outcome. | For that case, a scoped rerun record from the relevant maintainer; assess any resulting benefit separately. The November worked case is not a live assertion that nobody has rerun it since. |
| **Use-case proposal — TC** | For a proposed shared decision, an **Ostrom** question is who may decide, correct, appeal or refuse it under a participant-recognised rule. A **Cybersyn** question is what stays local, what signal crosses to the incubator level, and how a stalled handoff is escalated. These are questions opened by the proposal, not terms participants have accepted. | Start with a concrete handoff participants can describe and contest. Seek the recognised rule from the people concerned, and a trial or observed route for the coordination claim. A routable escalation does not by itself grant authority to act. |

The first row is missing evidence against an existing spec; the second is a mission proposal with a particular evidence gap; the third may still be missing the **question's contract**. Keep those distinctions when moving any of them into CI. A program hole `¿` applies only when a program needs an unsupplied typed value; none of these three situations requires inserting one just to mark what we do not yet claim.

## Proposed bridge: informal work → cited obligation → eligible click

The Mission-to-Room join makes an informal work item locatable and reviewable; it does not make it advanceable. For a War Machine click, the distinct outstanding integration is the **advanceability gate, prose-to-hole adapter, and shared receipt** described in codex-23's 2026-12-17 operator exchange and brought into this inquiry by Joe. That work is paused; the account is recording its acceptance boundary, not implementing or running a replacement.

Use the same `M-landscape-positioning` trace for the intended regression: **without the receipt, reject before G scoring**; **after the adapter produces a cited hole and the gate accepts its receipt, admit the candidate to scoring**. Keep the input trace fixed across the comparison. Selection and execution must consume the same advanceability receipt, not separately reinterpret its prose. For this account, a cited hole records the source and what remains unsupplied; it is not a completed specification, a solved hole, or authority to enact. Likewise an F-address helps locate the room but cannot stand in for the receipt. This regression is proposed, not a result of the Account CI gate; no next click follows from this note.

## What counts as transfer

An entry is transferable when it records **queue ID → named question → scoped subject and evidence → what is warranted → what would still change the answer**. This moves a reading into the account, not the work to “done.” Mark other material lenses as gaps as they emerge; don't fill the product by analogy. When new evidence arrives, revise only the affected entry and keep the previous standing and reason for the change. A valid eventual account may contain explicit unresolved claims; it cannot silently count them as proved or turn an analytical judgment into authority to act.
