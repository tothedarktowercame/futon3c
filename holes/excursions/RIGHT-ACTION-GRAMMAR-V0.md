# Right-action grammar v0

**Standing:** proposed flexiformal vocabulary; derived from Joe's 2026-12-17
operator turn and the bounded Cybersyn census.  It is not yet a canonical
schema, inference channel, benefit certificate, or claim that an action is
right.

**Purpose:** provide a layer above Xiaoxiang speech-act marks for describing
what an intended or completed action changes in a nested socio-technical
world.  Xiaoxiang continues to type the communicative move.  This grammar
types the action object, its holders, dependencies, and evidence.

## 1. Design rule: facets plus recursion, not one taxonomy

A speech turn normally has one salient primary intent.  A socio-technical
action can simultaneously alter an artifact, an institution, several people's
capabilities, and a containing ecosystem.  Therefore an action is a record
across orthogonal facets.  Records may contain or depend on other records.

### Facet A — recursive Place

`person | encounter | team | organisation | federation | population | ecosystem`

Every Place may contain smaller Places and participate in a larger one.
Authority and evidence do not automatically propagate across the boundary.

### Facet B — action phase

`perceive | model | deliberate | commit | act | maintain | observe | learn | repair`

These complement rather than replace the existing AIF/Xiaoxiang phases.  A
mission may traverse them repeatedly at several recursive levels.

### Facet C — intervention form

`artifact | practice | institution | resource-commitment | enabling-condition |
measurement-system`

The Cybersyn census adds relation-like forms that connect components:
`channel`, `transducer`, `autonomy-boundary`, `authority/revision-right`,
`escalation-path`, `model/simulator`, `decision-environment`, `constraint`,
`open-port/obligation`, and `maintenance-holder`.

### Facet D — normative dimension

`capability | need-satisfaction | autonomy | conviviality | equity | resilience |
ecological-standing | harm`

These dimensions are not exchangeable.  A gain in one does not erase a harm
or unmet floor in another.

### Facet E — evidence standing

`desired | proposed | specified | available | committed | enacted | observed |
participant-confirmed | independently-observed | certified | refused`

The sequence is not automatic.  For example, `enacted` does not entail
`beneficial`, and `participant-confirmed` does not entail an independently
observed population effect.

## 2. Record shape

```edn
{:action/id                 string
 :action/primary-function   keyword
 :action/phases             [keyword ...]
 :place/id                  string
 :place/kind                keyword
 :place/contained-by        string-or-nil
 :intervention/forms        [keyword ...]
 :source-holder/ids         [string ...]
 :affected-holder/ids       [string ...]
 :required-capability/ids   [string ...]
 :authority                 {:may-act [string ...]
                             :may-refuse [string ...]
                             :may-revise [string ...]}
 :resources                 [{:resource/id string
                              :provider/id string
                              :cost string} ...]
 :maintenance               {:holder/id string-or-nil
                             :obligation string
                             :standing keyword}
 :expected-benefit-path     [{:from string :relation keyword :to string} ...]
 :normative-dimensions      [keyword ...]
 :possible-harms            [{:harm/id string :holder/id string
                              :standing keyword} ...]
 :evidence                  [{:source string :standing keyword} ...]
 :contained-action/ids      [string ...]
 :depends-on-action/ids     [string ...]}
```

### Required refusals

A checker should refuse to promote an action to `committed` or beyond when:

1. an affected holder has no declared refusal route where refusal is required;
2. a technical artifact has no maintenance obligation or named unresolved
   maintenance gap;
3. an expected benefit path has no target holder;
4. a resource commitment has no provider or cost statement;
5. a containing Place is asserted but unresolved;
6. an observed gain is used to cancel a separately represented harm;
7. a downstream standing is inferred solely from the action's completion.

## 3. Apollo Commons pillars as functional transformations

The pillars are domains in which records can be grouped; they are not mutually
exclusive intervention forms.

| Pillar | Functional transformation | Typical open obligations |
|---|---|---|
| I — Education | encounter → durable capability | teacher/peer role, accessibility, transfer and persistence evidence |
| II — Incubation | possibility → viable collective arrangement | authority, stewardship, governance, maintenance |
| III — Research | uncertainty → inspectable knowledge | question holder, method, evidence boundary, independent review |
| IV — Design | need/constraint → usable artifact or practice | affected-user participation, revision rights, upkeep |
| V — Capital deployment | available resources → authorised maintained action | provider, decision rights, costs, repayment/return, harm and dependency review |

An incubated project may contain all five pillars.  A capital decision may
enable education and design while creating maintenance or autonomy costs.

## 4. Worked record: Apollo newcomer-tour example

This example records Joe's report that Judy Zhou described newcomer tours in
exchange for reduced membership fees as an existing Apollo Commons practice.
It does not independently verify the practice or claim that a FUTON demo has
improved it.

```edn
{:action/id "apollo/newcomer-tour-exchange-example"
 :action/primary-function :model
 :action/phases [:perceive :model]
 :place/id "apollo-commons"
 :place/kind :organisation
 :place/contained-by nil
 :intervention/forms [:practice :resource-commitment]
 :source-holder/ids ["joe-reporting-judy-description"]
 :affected-holder/ids ["apollo-newcomers" "apollo-members" "apollo-commons"]
 :required-capability/ids ["conduct-newcomer-tour" "authorise-fee-reduction"]
 :authority {:may-act ["apollo-authorised-members"]
             :may-refuse ["tour-participant" "apollo-authority"]
             :may-revise ["apollo-governance"]}
 :resources [{:resource/id "membership-fee-reduction"
              :provider/id "apollo-authority"
              :cost "foregone fee revenue; amount not recorded here"}]
 :maintenance {:holder/id nil
               :obligation "schedule tours and keep the exchange governable"
               :standing :open-port/obligation}
 :expected-benefit-path
 [{:from "newcomer-tour"
   :relation :may-support
   :to "newcomer-orientation-and-belonging"}
  {:from "fee-reduction"
   :relation :may-support
   :to "member-access"}]
 :normative-dimensions [:capability :need-satisfaction :equity :conviviality]
 :possible-harms
 [{:harm/id "coerced-or-undervalued-labour"
   :holder/id "tour-participant"
   :standing :proposed}]
 :evidence
 [{:source "Joe operator report of Judy Zhou call, 2026-12-16"
   :standing :participant-confirmed}]
 :contained-action/ids []
 :depends-on-action/ids []}
```

The record remains an observed description at the source boundary and a
proposed model of its mechanisms.  It cannot be promoted to a certified
benefit without evidence from the affected holders and the relevant Apollo
authority.

## 5. Speech-to-action bridge

```text
typed operator turn
  → interactional effect
  → commitment or refusal
  → right-action record
  → changed socio-technical component
  → capability/constraint transition
  → holder-specific observed consequence
  → revised belief and subsequent turn
```

The bridge preserves IDs between stages.  It does not infer a later stage from
an earlier one.  The feature is closed only when changing or removing the
typed operator-turn observation changes a named inference result while all
other inputs remain fixed.

## 6. Comparative-source matrix for the inquiry

| Tradition | Primary stress test for this grammar |
|---|---|
| Arthur | combinations, complementarities, path dependence, recursive technologies |
| Cybersyn | channels, recursion, autonomy, escalation, requisite variety |
| Illich | convivial use, limits, dependency, user control, professional monopoly |
| Ostrom | boundaries, rules, monitoring, sanctions, conflict resolution, nested governance |
| Lucas Plan | worker knowledge, socially useful production, alternative design |
| Mondragón | education, enterprise formation, federated governance, capital and solidarity |
| Max-Neef | plural satisfiers and non-substitutable needs |
| AIF/Xiaoxiang | inference phase and communicative intent |

This matrix routes future source work.  It does not claim that the listed
traditions have already been reconciled or that any one provides the master
taxonomy.

## 7. Promotion boundary

Version 0 is ready to serve as a worked design object, not as production
authority.  Promotion requires at least:

1. code the Cybersyn census and one counter-corpus with the record;
2. record every forced or ambiguous classification;
3. show one conforming nested action trace;
4. show one adversarial trace per required refusal;
5. prove that a typed operator-turn observation changes a downstream inference
   result and that its removal reverses the change;
6. review the normative fields with affected participants rather than deriving
   them solely from system literature.

