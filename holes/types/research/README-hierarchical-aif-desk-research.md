# Desk research: hierarchical AIF for the Triangle Cubed use case

Status: FUTON-side research, 2026-12-01. This is not a Triangle Cubed
specification and does not infer participant preferences from interview
aggregates.

## The main finding: three different hierarchies

### 1. Deep temporal and control hierarchy within an agent

In deep temporal active inference, higher levels change more slowly and
contextualise sequences at lower levels. A higher-level state can supply the
context or empirical prior for a lower-level episode. Pezzulo, Rigoli and
Friston additionally distinguish a control hierarchy, which propagates goals,
from a motivational hierarchy, which changes the precision or priority of
those goals. Higher levels orchestrate rather than replace lower controllers.

This supports a conservative FUTON hierarchy:

- interaction: seconds to minutes;
- mission or venture: days to weeks;
- incubator portfolio and institutional practice: months or longer.

It does **not** by itself establish that an organisation is an active-inference
agent.

### 2. Coupled inference among agents

Multi-agent work models agents observing one another, inferring one another's
states or types, and sometimes converging on joint action. Interactive
inference shows dyads jointly inferring a task goal from one another's
movements. The empathy model adds explicit self-to-other transformation: an
agent evaluates policies partly under a model of the other's perspective.
Its reported cooperation depends on reciprocal empathy; asymmetric empathy
permits exploitation. Thus “other-regard” is not equivalent to alignment.

For FUTON this suggests keeping, for each party:

- its own stated preferences;
- its beliefs about each other party's preferences and capabilities;
- the evidence and uncertainty behind those beliefs;
- reciprocity or asymmetry as an observable, not an assumed virtue.

Interview counts are observations about expressed stances. They are not a
collective preference vector.

### 3. A group as an emergent agent

The multi-agent literature distinguishes within-agent, between-agent, and
group-as-agent descriptions. “As One and Many” notes that work exists at all
three scales but that reconstructing an emergent group's generative model and
comparing it with those of its members remains open. A group-level Markov
blanket therefore requires evidence: a stable boundary, observations and
actions crossing it, persistence, and group-level preferences or policies
that cannot simply be attributed to one member.

For Triangle Cubed, `venture` and `incubator` should initially be modelled as
candidate agents, not asserted agents.

## Proposed research model

Keep the temporal hierarchy and the social coupling as two axes:

| temporal level | candidate hidden state | observations | candidate policies |
|---|---|---|---|
| interaction | current issue, commitments, uncertainty | consent-scoped dialogue acts, actions, outcomes | ask, answer, defer, object, act |
| mission / venture | work state, available capability, unresolved dependency | attributed or aggregated records and certificates | choose work, hand off, seek review, stop |
| incubator | capability distribution, venture needs, institutional constraints | per-venture summaries and externally warranted outcomes | allocate support, publish a practice, revise a rule |

At every level record separately:

1. the focal party's self-stated preferences;
2. each party's model of the others;
3. any genuinely shared and explicitly recognised constraint;
4. who may act and who may warrant the result;
5. the level's timescale and boundary;
6. what passes downward (context, permissions, precision, preferences);
7. what passes upward (summaries, prediction errors, exceptions,
   certificates).

The privacy-preserving Hazel projection can carry counts and sufficient
statistics upward while retaining attributable evidence behind the consent
boundary.

## Three hypotheses, not one claim

- **H-TEMPORAL:** a slower mission/venture state improves prediction and
  selection over an interaction-only model.
- **H-SOCIAL:** explicit uncertain models of other parties improve coordination
  over treating all observations as coming from one preference owner.
- **H-GROUP:** some venture or incubator has a stable enough boundary and
  recognised policy/preferences to justify a group-as-agent model.

H-TEMPORAL can be tested without H-GROUP. H-SOCIAL can be tested while parties
disagree. H-GROUP is the strongest and should remain a typed hole until its
boundary and group-level acts are witnessed.

## Minimum empirical comparisons

- hierarchical temporal model versus interaction-only baseline;
- separate-party preference model versus pooled-preference baseline;
- reciprocal versus asymmetric perspective-taking;
- attributed private evidence versus aggregate Hazel projection;
- candidate group boundary versus the same events explained as individual
  actions and communication.

Do not use “more agreement” as the sole score. Also measure prediction,
calibration, retained disagreement, exploitation/asymmetry, correction after
misunderstanding, and whether a second reader can reproduce the certificate.

## Primary reading set

- Pezzulo, Rigoli & Friston (2018), *Hierarchical Active Inference: A Theory
  of Motivated Control*. https://doi.org/10.1016/j.tics.2018.01.009
- Friston et al. (2017), *Deep temporal models and active inference*.
  https://pmc.ncbi.nlm.nih.gov/articles/PMC5461873/
- Da Costa et al. (2020), *Active inference on discrete state-spaces: A
  synthesis*. https://pmc.ncbi.nlm.nih.gov/articles/PMC7732703/
- Albarracin et al. (2026), *Empathy Modeling in Active Inference Agents for
  Perspective-Taking and Alignment*. https://arxiv.org/abs/2602.20936
- Tschantz et al. (2022), *Interactive inference: a multi-agent model of
  cooperative joint actions*. https://arxiv.org/abs/2210.13113
- Hipólito et al. (2024), *As One and Many: Relating Individual and Emergent
  Group-Level Generative Models in Active Inference*.
  https://pmc.ncbi.nlm.nih.gov/articles/PMC11853804/

