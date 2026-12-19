# One FUTON specification slice: proof before credit

**Design sheet · 2026-12-19 · checked against source and retained records, not a new runtime or causal verdict.** This is one typed wiring slice, not a proposal to change the registry, the Lexicon, the Herd page, or the benefit graph. It instantiates the [specification seam](RIGHT-ACTION-HAZEL-CROSSWALK-V0.md#specification-seam-authority-theory-and-benefit) on an existing FUTON practice: using a recorded test to judge a claim without automatically rerunning it.

## 1. Lay out the wires without joining the wrong ones

```text
IMPLEMENTATION                                  REVIEW / POSSIBLE BENEFIT
[test-registry · Lexicon entry]
 RunRecordRef × ReviewContext
   │
   ├─ check-currency! ──► Current(recorded result) | Refusal
   │                            │
   │                            └─ a current failure is still a failure
   └─ check-record! ────► Warrant(record, context) | Refusal
                                │
                                └─► [reviewer's decision to rely / rerun / contest]
                                    proposed use seam; no matching episode pinned here

RECORDED METADATA (not an execution or causality assertion)
 test-registry ◄── of ── K4 Proof before credit
                          └── positive enlarges ──► R-K4
                                  └─ R-K4 is of people-who-run-the-stack

INDEPENDENT OBSERVATION ON A DIFFERENT ROUTE
 page checker → another agent reviews → findings / scoped review recorded
             (the R-K4 witness named in the packet; not a registry check)
```

`ReviewContext` here names the repository and reviewer-supplied changed paths; the registry reads the pinned scope, load closure, environment and log against that context. The two output sums above are explanatory names for the actual [Clojure outputs](../../src/futon3c/test_registry.clj#L1125), not a new wire schema. A `Warrant` here means the run satisfies the registry check. It does not, by itself, establish that a separate reviewer used it or had the standing to close the larger claim.

**Source for the metadata lane:** `~/storage/cascade-live/capability-load/v1-as-written.edn` records `K4 of test-registry`, `K4` positively `enlarges` `R-K4`, and `R-K4 of people-who-run-the-stack`. `R-K4` is the ability to rely on a claim checked by someone other than its author. The packet itself says the `R-K4` witness did not go through the registry. Its cited 2026-11-30 02:54Z entry in `~/storage/cascade-live/page-reviews.json` records another agent inspecting `cascade_live_verify.py` at `379e0d178` **and finding defects**. The 18:20Z entry at `b27a2f05a` records further checks, repaired issues, and remaining scope limits. Neither entry demonstrates a registry-mediated instance, a measured saving, or routine deployment benefit. No `M-warrant-limit builds K4` edge is assumed: the packet puts that mission's cited `builds` edge on `K1b`.

## 2. Specify what each judgment can say

| Reading | Testable claim or question | Owner / evidence to use | Standing on this slice |
| --- | --- | --- | --- |
| **Arthur · composition** | A pinned run record and a compatible review context can feed the two distinct queries. A current failure can be read back but cannot pass the warrant check. | Registry code and [pytest round-trip test](../../test/futon3c/test_registry_pytest_test.clj#L137). | Mechanism and negative control located in code/test; not rerun for this sheet. |
| **Simondon · associated milieu** | Reviewers reuse current records; relevant drift leads to appropriately scoped reruns; new records feed subsequent reviews. Does this maintain the practice rather than merely produce ledger traffic? | Joined, attributable observations of review, drift, rerun, and later use. | Open: no such same-route sequence pinned here. The interface supports asking the question. |
| **Ostrom · who may decide or revise** | Who may submit, rely on, or challenge a warrant, and who revises what counts as relevant drift? What happens if authors and reviewers disagree? | A versioned, recognised deployment rule plus role/decision records; not the registry's result alone. | Open: caller supplies review context, but that fact does not establish institutional standing. |
| **Benefit · proof before credit** | Can the named operators rely on independently checked claims, for this mechanism and scope? | The capability packet and its source for the recorded path; a separate registry-linked review and holder observation for the proposed route-specific claim. | Path recorded; independent page review observed on a different route; registry-mediated gain unverified here. |

**Controls.** (1) Current failing record → `current? true` with a recorded failure, warrant refusal `:not-a-warrant`. (2) Alter a loaded dependency → typed drift refusal, not a silently current record. Both contrasts are in the existing test. (3) Offer the page review as if it had used the registry → reject that join even if it supports the broad `R-K4` account. (4) In a virtual-population version, let the original reviewer leave and a new reviewer contest a scope decision. If the mechanism can only model Joe as author, reviewer and rule owner, the social specification is still missing a distinction; a simulated success is not participant recognition.

## 3. Where DiagramProver fits

Reuse the [Lexicon-first causal mechanism map](../labs/M-diagramprover/capability-proof-futon-causal.edn) for identity, what changes at each seam, and the distinction between implemented, observed, partial and hypothesised edges. Its [coverage output](../labs/M-diagramprover/capability-proof-futon-lexicon-coverage.edn) lists test-registry as **actualised support**, not a standalone causal node; its coarse `DiagramProver → capability-proof` edge is partial. This sheet refines one support seam without silently promoting that edge or claiming that the whole mechanism map has a D1 receipt.

There is a separate, useful precedent for causal claims: the [DiagramProver collaboration causal specification](../labs/M-diagramprover/pbloom-collaboration-causal-spec.json) and [its retained receipt](../labs/M-diagramprover/pbloom-collaboration-receipt-v1.edn). It distinguishes structural identification given a measured adjustment variable from having the cohort/beneficiary observations needed to estimate an effect. If we later ask **whether warrant readback rather than rerunning changes reviewer time or adjudication errors**, that would need just such a separately declared treatment, outcome, population and measurement boundary. It does not follow from a wiring check, the positive `enlarges` edge, or the page-review episode; there is no new causal claim in this sheet.
