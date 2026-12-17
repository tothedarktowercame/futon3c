# E-mozilla-fellowship-routemap — version 4 route from capacity-herd to the Fellowship

**Status:** OPEN — route map, not application copy and not an implemented simulation.  
**Opened:** 2026-12-16, Joe with codex-35.  
**Host surfaces:** `~/mozilla-fellowship-draft-v3.md` and the existing public
`https://zone.hyperreal.enterprises/wip/capacity-herd.html` interactive essay.  
**Relevant prior work:**
`futon4/holes/labs/M-implementation-reconsidered/CYBERSYN-FOR-TC.md`,
`futon7/holes/labs/E-island-cybersyn/`, and `~/max-neef-grid.md`.

## HEAD

Joe's proposed next move has two connected parts:

1. revise the Mozilla Fellowship application around the causal and evidential
   account now visible in the public p(bloom) essay; and
2. add a summary section to that essay in which readers can explore how
   population size, coordination investment, and specific FUTON-related
   technical choices move distributions over population and ecosystem
   outcomes, ranging from a declared 95% p(bloom) threshold to a total
   p(doom) scenario.

The missing conceptual joint is the intermediate level. Max-Neef supplies a
non-substitutable human-needs outcome space. Cybersyn supplies nested
coordination and escalation across operational levels. Neither, by itself,
defines a firm or collective as a locus of capacity between a person's
capabilities and population-wide outcomes.

This excursion is the route map for filling that joint while inhabiting the
two surfaces that already exist. It does not authorise a new simulation
platform or measured claims that the current evidence cannot support.

## 1. What version 4 should change in the Fellowship draft

Version 3 has the right components, but the public essay now provides the
proposal's organising question:

> Can a working collective use an inspectable account of its human–AI work to
> increase the probability that a named population acquires a durable
> capability—and determine whether that actually happened?

Revise these six fields first:

1. **Project Summary.** Lead with the question above. Introduce Cascade Live,
   DiagramProver, and the Active Inference machinery as means, rather than as
   a list of systems the reader must understand before reaching the claim.
2. **Target Users.** Name the role before the organisations: members and
   stewards of small working collectives who coordinate AI-assisted work but
   lack a shared account of contributions, capabilities, consequences, and
   unresolved obligations. State separately the evidential standing of
   Triangle Cubed and Apollo Commons as prospective settings.
3. **Traction.** Lead with the live public exhibit, the working registry and
   benefit certificates, and the carefully qualified Dallas/Santa Fe cases.
   Keep commit count, if at all, as engineering scale rather than benefit.
4. **Impact.** Organise the answer around five distinctions: activity is not
   benefit; an artifact is not durable capability; one participant's gain is
   not population benefit; a promising composition is not a collective
   decision; and positive capability evidence does not cancel harm.
5. **Milestones.** Move from component-led quarters to evaluation-led
   quarters: specify the first population/capability/horizon claim; co-design
   the intervention, alternative, governance, measures and harm checks; run a
   bounded case; compare predicted and observed consequences and publish the
   reusable method. Place the technical systems inside those quarters.
6. **Public Benefit.** State that the public output is not one universal
   p(bloom) score. It is an open method for keeping population–capability–
   horizon claims distinct and making the intervention, alternative,
   provenance, maintenance costs, and harms inspectable.

Before application use, make a plain editorial pass over version 3
(`multidiscplinary`, `interseted`, `less iis said`, `what happens`, and
`Since 2012 I have been` are known examples).

## 2. The three-level capacity model

The essay already has particular interactions, named capabilities, fictional
collective compositions, and population-level p(bloom) claims. The summary
should connect them with three explicitly different carriers:

### Individual level — capabilities

`X_i(t)` is a distribution over the durable things person `i` can do at time
`t`, with the evidence and uncertainty that support the reading. Attendance,
activity, an artifact, and self-report are possible observations, not
capability by definition.

### Collective level — capacity

A collective's capacity is not the mean or sum of member capabilities. Define
`C_j(t)` as the distribution over durable functionings that collective `j` can
reliably produce and maintain from:

- its members' capability distributions;
- coordination investment (observation, communication, escalation,
  independent evaluation, and decision time);
- capital and other scarce resources;
- technical choices, including the FUTON capabilities and benefits in use;
- governance, consent, attribution, and authority;
- maintenance and stewardship; and
- dependencies on commons, suppliers, and client settings.

Equivalently, `C_j` is a feasible functioning set with a reliability measure,
not an inventory of people or software. A firm with excellent individuals can
have low capacity when coordination, authority, maintenance, or a required
role is absent. A collective can retain capacity after a member leaves when
knowledge, infrastructure, governance, and replacement paths persist.

This is the missing meso layer joining Max-Neef and Cybersyn. Cybersyn-style
coordination changes the collective transformation kernel; it does not itself
specify the desired outcomes. Max-Neef supplies outcome dimensions and the
non-substitution rule; it does not itself specify how a collective produces
or maintains them.

### Population/ecosystem level — need and harm distributions

`Y_{P,T}` is a joint distribution at horizon `T` over:

- population capabilities or functionings;
- the nine Max-Neef needs, kept in separate coordinates;
- their holders (collective members, client organisations, and the people
  those organisations serve);
- maintenance, commons, and ecological standing; and
- separately represented harms, exclusion, burden, displacement, and
  irreversible losses.

Do not sum the need coordinates or net one holder's gain against another
holder's loss. The existing needs-ledger work gives the compositional route:
economic good → client functioning/satisfier → human need, with embodied debts
travelling through suppliers and no exchange rate between needs.

The whole chain is a composition of uncertain transformations:

```text
member capability distributions X
  -- collective transformation K_C(coordination, capital, technology,
                                     governance, maintenance) -->
collective capacity distribution C
  -- ecosystem/satisfier transformation K_E(settings, commons, institutions) -->
population and ecosystem outcome distribution Y
```

The interactive essay should expose these transformations rather than hide
them behind a single output number.

## 3. Bloom, mixed outcomes, and doom are regions, not a slider

For a declared intervention `I`, evidence boundary `E`, population `P`, and
horizon `T`, define regions in the outcome space before calculating anything:

- **Bloom region `B`:** the named population capability clears its declared
  persistence threshold, every required need floor clears, and every declared
  harm/commons ceiling holds.
- **Doom region `D`:** at least one declared catastrophic or difficult-to-
  reverse boundary is crossed (for example collapse of a required commons,
  severe deprivation, unrecoverable exclusion, or loss of the collective's
  ability to maintain the intervention).
- **Mixed/undetermined region `U`:** everything else, including gains with
  harms, partial coverage, recoverable failure, and insufficient evidence.

Then:

```text
p(bloom) = Pr(Y in B | do(I), E)
p(doom)  = Pr(Y in D | do(I), E)
```

`p(doom)` is not `1 - p(bloom)` unless `B` and `D` have been declared an
exhaustive partition, which they normally are not. A “total p(doom)” setting
means all simulated probability mass lies in the declared doom region under
the displayed assumptions. It must never be presented as a real-world
forecast merely because a reader moved a dial.

The existing 95% p(bloom) idea is a decision threshold, not an observed fact:
show `Pr(B) >= .95` as a rule a community may select, alongside the cost of
false confidence, the residual probability mass, and which dimensions fail
the threshold.

## 4. Proposed summary section for capacity-herd

Working title: **From a promising composition to an outcome distribution**.
Place it after the current population/ecosystem discussion so it summarises
the essay rather than interrupting the Dallas/Santa Fe and Common Light
accounts.

### Controls

Keep the first control set small and interpretable:

1. **Population size and heterogeneity** — cohort size plus a visible choice
   of homogeneous/mixed starting capability distributions. Size must not
   silently stand in for diversity or network structure.
2. **Coordination investment** — a bounded allocation across observation,
   communication, escalation, independent evaluation, stewardship, and
   maintenance. More coordination has cost and delay; it is not monotonically
   good.
3. **Technical choices** — toggles or allocations tied to existing FUTON
   relations, such as attribution, traceable handoffs, open infrastructure,
   independent evidence, pattern reuse, and maintained shared stores. Each
   choice names the exact capability/benefit relation and its assumed effect;
   no generic “use FUTON” boost is allowed.
4. **Governance and authority** — whether affected participants can contest,
   refuse, revise, and maintain the intervention. This must not be hidden
   inside coordination investment.
5. **Decision threshold and horizon** — including the proposed 95% bloom
   threshold and a declared persistence horizon.
6. **Shock/counterfactual** — the explicit alternative plus one bounded shock
   such as member loss, maintenance withdrawal, reporting lag, resource cut,
   or commons degradation.

Every control needs an assumptions disclosure. A reader changes a model
parameter, not the underlying evidence and not the truth of a benefit claim.

### Plots

Use distributions rather than traffic-light totals:

- **Need small multiples:** one density, interval, or empirical CDF per
  Max-Neef need, baseline versus intervention. Preserve nine coordinates.
- **Holder strata:** show members, client organisations, and people served
  separately so gains and debts cannot be netted across holders.
- **Bloom/mixed/doom mass:** a three-region probability display whose areas
  sum to one, with threshold boundaries inspectable.
- **Collective-capacity frontier:** a two-dimensional slice through the meso
  feasible set, showing how coordination or a technical choice changes the
  attainable distribution rather than claiming a scalar capacity score.
- **Sensitivity/phase plot:** population size on one axis, coordination
  investment on the other, colour/facets for `Pr(B)`, `Pr(D)`, and the
  dominant unmet need or harm boundary. Technical choices select comparable
  panels rather than adding an unexplained multiplier.
- **Uncertainty decomposition:** distinguish parameter uncertainty, outcome
  variation, and missing evidence. “Unknown” must remain drawable.

Start with one worked Common Light configuration and its explicit alternative.
Do not begin with a universal model covering every recorded FUTON benefit.

### Model standing visible on the page

The first version will be a **synthetic prior-predictive teaching model**.
Label it that way beside every plot. Its purpose is to show how assumptions
compose and where evidence would enter. It is not an estimate of Apollo
Commons, Triangle Cubed, Dallas, Santa Fe, or a general population.

The page should show, per run:

- parameter values and seed;
- which values are assumptions, observations, or fitted quantities;
- the intervention and explicit alternative;
- the outcome-region definitions;
- missing evidence and sensitivity;
- the model/version digest; and
- a downloadable run record sufficient to reproduce the plots.

## 5. Work route

### R0 — preserve the two WIP baselines

Pin the current fellowship draft and generated essay revision. Record that
the essay is public-facing but still WIP, and that this excursion does not
promote its illustrative cases into measured findings.

### R1 — specify one outcome space on paper

For Common Light only, enumerate the finite outcome coordinates, holder
strata, bloom boundary, doom boundary, mixed region, horizon, intervention,
and alternative. Reuse the present readiness table and Max-Neef/Cybersyn
sources. No UI yet.

### R2 — specify the collective transformation

Write the smallest `K_C` that can fail for recognisable reasons: missing
role, coordination overload, insufficient maintenance, authority refusal,
resource constraint, or commons damage. State which proposed FUTON technical
choices change which parameter and why.

### R3 — create an auditable synthetic fixture

Produce one versioned input and output fixture. Check probability
normalisation, non-substitution between needs, holder separation, bloom/doom
non-complementarity, monotonic claims actually made by the model, and at least
one adverse case where more coordination or more technology worsens an
outcome.

### R4 — add the summary to the existing essay

Only after R1–R3 pass, add controls and plots directly to
`capacity-herd.html` through its existing generator. Preserve the narrative,
accessibility, mobile fallback, source disclosures, and reproducible run
record. Validate the complete reading path and controls with Playwright.

### R5 — write fellowship version 4

Revise the six application fields from §1 using only claims supported by the
essay and its evidence. The interactive outcome-space model may be described
as a proposed Fellowship method until R4 is public; after R4 it may be
described as a synthetic, inspectable prototype, never as an evaluated
intervention.

### R6 — earn empirical parameters later

If a collective agrees to a case, governance and consent precede data. Replace
assumed parameters one at a time with observations, retaining the synthetic
baseline and showing how the posterior or empirical distribution changed.

## 6. Typed holes

### H1 — collective capacity carrier

- **WANT:** a finite carrier for `C_j(t)` that distinguishes feasible output,
  reliability, persistence, and maintenance.
- **HAVE:** individual capabilities, fictional role compositions, Cybersyn
  nested coordination, and the needs ledger.
- **DISCHARGE:** one Common Light carrier whose states and transition inputs
  are enumerable and whose failure modes reproduce the prose distinctions.

### H2 — technical-choice effects

- **WANT:** evidence-backed mappings from specific FUTON choices to parameters
  in `K_C` or `K_E`.
- **HAVE:** graph reachability from work to capabilities/benefits and several
  case narratives.
- **DISCHARGE:** for every enabled choice in the UI, name an exact relation,
  effect direction, uncertainty, and falsifier. Reachability alone is
  insufficient.

### H3 — doom boundaries

- **WANT:** declared catastrophic or difficult-to-reverse regions by holder
  and need/ecosystem coordinate.
- **HAVE:** commons collapse in the island model, needs debt, harm checks, and
  maintenance failures.
- **DISCHARGE:** a reviewed Common Light boundary set that does not convert
  ordinary failure or missing evidence into “doom”.

### H4 — empirical identification

- **WANT:** an identifiable comparison and observation process for a real
  collective.
- **HAVE:** the present p(bloom) estimand and readiness table.
- **DISCHARGE:** consented population, intervention, alternative, assignment
  or adjustment strategy, instruments, evaluator, horizon, missing-data rule,
  harm observations, and provenance.

## 7. Acceptance criteria for this route map

The route is ready to turn into build work when:

1. Joe accepts or revises the definition of collective capacity as the meso
   carrier.
2. One Common Light outcome space has finite coordinates and explicit
   bloom/mixed/doom regions.
3. The controls each name the model parameter and evidence standing they
   alter.
4. At least one plotted adverse case prevents “more coordination/FUTON is
   always better” from being baked into the model.
5. The public summary remains legible without operating the controls.
6. Version 4 of the fellowship draft can cite the synthetic model without
   describing it as an empirical result.

## Non-claims

- This excursion does not claim that Max-Neef's needs form a probability
  model or that Cybersyn supplies a welfare function.
- It does not equate firms, collectives, or populations.
- It does not define `p(doom)` as `1 - p(bloom)`.
- It does not infer a quantitative effect from a FUTON graph relation.
- It does not claim that coordination investment is monotonically beneficial.
- It does not claim that one need can compensate for another, or one holder's
  benefit for another's harm.
- It does not claim that the current public cases identify causal effects.

## Interface signature — synthetic outcome panel

### Input ports

| Port | Type | Source | Meaning |
|---|---|---|---|
| `population` | finite integer enum | scenario fixture | Number of people exposed to scale benefit and coordination load. |
| `coordination` | bounded proportion | scenario fixture | Investment that both pools capacity and creates population-sensitive overload. |
| `technology` | finite enum | FUTON benefit vocabulary + declared assumptions | Baseline, traceable handoffs (B11), public evidence (B11/B16), or funded care. A benefit relation does not supply an effect size. |
| `shock` | bounded proportion | scenario fixture | Adverse pressure on capacity and maintenance. |
| `decision-target` | probability | reader-selected rule | The threshold applied to `p(bloom)`; it does not change the distribution. |

### Output ports

| Port | Type | Consumer | Meaning |
|---|---|---|---|
| `outcome-mass` | `{bloom, mixed, doom} -> probability` | `capacity-herd.html` | Three disjoint regions whose mass sums to one; doom is not the complement of bloom. |
| `typed-scenario` | input tuple + standing | essay reader/reviewer | The assumptions responsible for each displayed distribution. |
| `adverse-witness` | paired scenarios | model test + essay reader | A 500-person case in which increasing coordination from 50% to 100% worsens the synthetic distribution. |

### Composition constraint

The Python model is the only producer of numeric scenario results. The page
generator renders those results as a static fixture, checks the required claim
boundaries, and the browser test verifies the published DOM. No page label,
FUTON relation, or visual treatment may promote an assumed coefficient to an
observed effect.
