# p(bloom) collaboration contribution — day-zero contract

This contract makes the Fellowship's connection to p(bloom) calculable without
pretending that the day-zero demo has measured a probability.

## The quantity

For a named beneficiary population `P`, lasting capability `K`, time horizon
`T`, collaborative intervention `I`, and evidence boundary `E`, the elementary
contribution is the causal contrast

```
Delta_bloom(P,K,T,I;E)
  = Pr(lasting population capability K at T | do(I=1), E)
  - Pr(lasting population capability K at T | do(I=0), E).
```

The outcome is not “an artifact exists”, “someone participated”, “engagement
rose”, or “a mission completed”. It is bound to the existing Lean semantics:

- `BenefitShape.Benefits`: strict capability growth;
- `Horizon.LastingBenefit`: the gain persists rather than becoming a dark room;
- `Population.Capability`: a non-empty population holds the capability, not
  merely one exceptional witness;
- `CooperativeCascade.MutualBenefitCertificate`: a bilateral claim needs a
  gain and attribution evidence for each named party.

Possible harms use separate outcomes. They remain visible beside the benefit
contrast and are not collapsed into a net score by an unexamined exchange
rate. Contributions with different beneficiaries, capabilities, horizons, or
harms form a vector; the system may compare or aggregate them only after an
explicit value judgment supplies the commensuration rule.

## What DiagramProver contributes

[`pbloom-collaboration-causal-spec.json`](pbloom-collaboration-causal-spec.json)
states the treatment, mechanisms, outcome, confounding context, sensors, and
current evidence strength. DiagramProver checks that:

1. the graph is a valid DAG and has a canonical string-diagram projection;
2. the intervention-to-benefit effect is structurally identifiable;
3. the current model requires adjustment for pre-episode selection and project
   context (`C0`);
4. the outcome is connected to the Lean benefit predicates rather than to an
   activity proxy;
5. absent beneficiary and harm observations remain explicit.

Run from the `futon3c` root:

```
bb -cp src holes/labs/M-diagramprover/check_pbloom_collaboration.clj
```

The checker produces a receipt, not a probability. Structural identification
means that the causal quantity has an estimand if the declared observations
are collected; it does not mean that the quantity is numerically estimable
from today's single selected episode.

## Day-zero Dallas chain

The existing evidence supplies this bounded path:

```
Dallas collaboration
  -> Joe gains IR understanding
  -> Joe contributes an IR interpreter and EmitPython
  -> mfuton gains a previously missing execution path
  -> possible later PaperPrinter use
  -> [missing] named reader before/after observation
  -> [missing] lasting population capability certificate.
```

The middle of the path has Git receipts and a passing mfuton regression. The
episode attribution is Joe's report. The later technical dependency is only
partly established, and the final reader benefit is unobserved. The valid
day-zero conclusion is therefore:

> The collaboration-to-capability effect has a mechanically checked causal
> estimand, and the current trace demonstrates several mechanisms, but no
> numerical p(bloom) contribution is yet warranted.

## How one contribution joins the same calculus

Every proposed contribution can instantiate the same typed record:

```
beneficiary + capability + horizon
+ intervention / no-intervention contrast
+ causal diagram and identification receipt
+ benefit and harm observations
+ Lean certificate standing
= one bounded Delta_bloom component.
```

This gives FUTON a common calculus without claiming that all benefits are the
same. A mission can contribute a new component, improve its evidence boundary,
or change its estimated contrast. Cascade Live can display those state changes;
DiagramProver can check their causal derivation; Lean fixes what counts as a
capability benefit; empirical observations supply the probabilities.

## Next empirical move

For the Dallas/PaperPrinter branch, the smallest useful addition is not another
artifact receipt. It is a named reader cohort with:

1. a baseline task that requires understanding or checking an AI-produced
   proof;
2. exposure to the readable-proof intervention and an explicit alternative;
3. a later task showing whether the capability transfers and persists;
4. recorded exclusions, displaced work, and other possible harms.

That would change the current standing from `identified-not-estimated` toward
an actual p(bloom) contribution estimate.
