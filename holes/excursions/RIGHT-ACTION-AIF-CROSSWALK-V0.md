# Right-action vocabulary × recursive AIF crosswalk v0

**Standing:** design crosswalk, not an implementation or proof of benefit.

**Question:** can one recursive active-inference architecture organise several
social and technical vocabularies without reducing them to one dimension or
turning the architecture into a universal doctrine?

## Read sources

This crosswalk was checked against the public pages as served on 2026-12-17:

- `wm-lean-supplement.html`, SHA-256
  `40f9d9e8ddb69b2d0fa2a0e888ef9db06e09948c8a4c1a9ef668d539fb87bc99`;
- `aif-cascade-squares.html`, SHA-256
  `e30b714bbbc387c5158b2574ddedfd96493de5fadde58c17e759f136b16702e0`.

The supplement states two different scopes which must remain distinct:

1. generic `AIF.SelectThenAct` processes may nest at any depth; the same
   perception, choice, action, and learning loop repeats at different scales;
2. the exact current War Machine application profile has three control layers:
   task selection → cascade construction → action selection, with no direct
   task-to-action edge.

A “virtual War Machine” with more levels is therefore a new profile built from
the generic join, not a claim that the present three-level profile already has
those levels.

## 1. What is invariant and what varies

### Invariant at every declared level

Each level must expose:

```text
typed observation
  → belief under candidate policies
  → predicted outcomes and expected free energy
  → selected admissible policy
  → exact enactment witness
  → next observation and learning
```

Each adjacent pair of levels must also expose:

- `join-down`: what the containing level hands to the contained level;
- `join-up`: how the contained level's stopped state becomes an observation at
  the containing level;
- the policy set, horizon, evidence boundary, and exact action carrier at that
  level;
- an autonomy boundary stating what the contained level retains rather than
  silently treating descent as command.

### Varies by level

The following are parameters, not universal contents:

- states and observations;
- allowable actions and stopping action;
- outcome and harm dimensions;
- pattern/component library;
- holders and affected population;
- preference vector and thresholds;
- horizon and precision;
- authority, refusal, revision, and maintenance holders.

This is how one machine can organise several vocabularies without claiming
that every level has the same ontology.

## 2. Right-action fields at the AIF seams

| AIF square / seam | Right-action material it reads or produces | Refusal needed |
|---|---|---|
| Structured observation | component states, holder reports, refusals, maintenance standing, separate harms | reject absent provenance and untyped holder |
| Belief state | uncertain current capabilities, constraints, and component availability | do not turn a report into an observed effect |
| Forward model: model | mechanisms connecting components, actions, capabilities, and holder consequences | reject a mechanism with no declared assumptions |
| Candidate policies | admissible right-action records or coherent cascades of them | reject missing authority, refusal route, or required component |
| Preferences `C` | vector of holder-specific needs, capabilities, autonomy, conviviality, equity, resilience, ecology, and harms | no scalar cancellation across holders or dimensions |
| Rollout | predicted component transitions and downstream consequences over the declared horizon | keep prospective effects distinct from enacted effects |
| Expected free energy `G` | risk/ambiguity/learning value relative to the preference vector and evidence boundary | no unsupported probability or universal benefit score |
| Posterior / selection | weight over admissible policies, with habit separately visible | repeated selection does not establish goodness |
| What is handed down | selected outcome/constraint plus the contained level's local action space | descent must preserve the autonomy boundary |
| Enactment | exact action ID, holders, resources, component change, and world witness | a record of construction is not evidence that the world changed |
| Join up | stopped lower state, evidence, residuals, harms, and maintenance obligations | no aggregate green that hides a red residual |
| Structure learning | update mechanisms, channel trust, and policy habit from witnessed traces | do not learn normative legitimacy from frequency alone |

## 3. Traditions as lenses, not rival machines

The AIF loop supplies control positions.  Each tradition constrains particular
positions and may expose missing fields.  None replaces the whole loop.

| Vocabulary / tradition | Primary AIF positions constrained | Characteristic question |
|---|---|---|
| Arthur | forward model, candidate composition, rollout, structure learning | Which complementary components combine, inherit, and open new combinations? |
| Cybersyn | observation channels, precision, joins, autonomy boundary, escalation, learning | Which recursive level needs which representation, and what must remain local? |
| Illich | preferences, admissibility, enactment, maintenance | Does the tool enlarge convivial agency or produce dependency and monopoly? |
| Ostrom | candidates, authority/refusal, monitoring observations, sanctions/repair, nested joins | Who makes and revises rules, monitors use, and resolves conflict? |
| Lucas Plan | observation, candidate generation, preference formation, enactment | Can worker knowledge generate socially useful alternatives? |
| Mondragón | recursive Places, education, governance, capital, maintenance | How do learning, enterprise, federation, and solidarity reproduce capacity? |
| Max-Neef | preference vector, outcome space, benefit/harm observation | Which non-substitutable needs and holders are affected by each satisfier? |
| AIF/Xiaoxiang | typed observation and communicative transitions throughout the turn | What inference or coordination move is this turn making? |

The architecture is deliberately incomplete without these lenses.  A lens may
also challenge the architecture: for example, Illich may reject an apparently
optimal policy because the mechanism destroys user autonomy.

## 4. Apollo pillars are libraries, not fixed control levels

The five Apollo Commons pillars can index pattern/component libraries available
at any recursive level:

| Pillar | Candidate library contribution | Typical observations and outcomes |
|---|---|---|
| Education | teaching, peer learning, apprenticeship, accessibility | capability acquisition, transfer, persistence, exclusion |
| Incubation | team formation, governance, stewardship, organisational experiments | viable arrangement, unresolved role, conflict, maintenance |
| Research | questions, methods, evidence boundaries, independent review | reduced uncertainty, reproducibility, contested finding |
| Design | participatory specification, prototype, revision, upkeep | usable artifact/practice, autonomy, burden, failure |
| Capital deployment | budgeting, investment, common assets, obligations | enabled action, dependency, repayment/return, opportunity cost |

They should not be hard-coded as five successive machine levels.  At a task
level they classify available work; at a project level they classify coherent
cascades; at an institutional level they may be nested Places with their own
local loops.  Which interpretation applies must be declared in the profile.

## 5. Example recursive profile

```text
L0 federation / ecosystem
   selects: which population capability and harm boundary to address
   hands down: outcome vector, evidence boundary, resource ceiling

L1 organisation / Apollo Commons
   selects: which pillar-spanning programme to authorise
   hands down: authority, budget, maintenance and evaluation obligations

L2 project / incubated collective
   selects: which socio-technical component cascade to construct
   hands down: fitted component requirements and local constraints

L3 team / mission
   selects: which bounded work unit to undertake
   hands down: specification, acceptance bar and evidence requirements

L4 interaction / enactment
   selects: one coherent action unit
   returns: world change, participant response, residuals and harms
```

Every level runs the same abstract loop but uses a different state space,
policy library, holder set, preference vector, and horizon.  A lower level may
refuse or return an unfilled obligation rather than fabricate satisfaction of
the level above.

## 6. Anti-State-apparatus constraints

Hinging vocabularies off one control grammar becomes totalising unless the
profile enforces at least:

1. **plural models:** each level names its model holder and permits contested
   alternatives;
2. **local autonomy:** `join-down` transmits constraints and desired outcomes,
   not an unlimited command;
3. **right of refusal:** affected holders and lower Places have typed refusal
   routes;
4. **no ontology capture:** a vocabulary can add a dimension or reject a
   candidate without being translated into one master score;
5. **visible transduction:** every cross-level compression states what it
   discards;
6. **separate harms:** positive evidence cannot cancel a different holder's
   harm;
7. **maintenance and exit:** every built component names upkeep, dependency,
   and a route for disengagement;
8. **federated learning:** lower-level evidence may revise the containing
   model, while mere selection frequency cannot establish legitimacy.

The invariant is the inspectable loop and its joins, not a central catalogue
of permissible life.

## 7. Exact boundary for implementation

This crosswalk does not add levels to the current War Machine.  A first
executable extension would need to:

1. declare one additional profile level and its state/action/outcome types;
2. define both joins and the autonomy/refusal contract;
3. supply one conforming trace from observation through enactment and return;
4. plant a task-to-action bypass, missing lower stop, erased harm, and
   unauthorized downward command; all must reject for named reasons;
5. prove that the profile is an instance of the generic nested AIF join without
   altering the verified current three-layer profile.

