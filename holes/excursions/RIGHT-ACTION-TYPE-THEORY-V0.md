# Right-action type theory v0

**Standing:** design object, not a canonical schema, implemented Hazel module,
or proof that any action is right.

**Question:** how can Arthur, Simondon, Cybersyn, Illich, Ostrom, Max-Neef,
Lucas, Mondragón, and AIF organize one inquiry without being flattened into a
score or installed as rival total systems?

## 1. Shared carriers

The theories inspect a common typed record graph:

```text
Action       Place        Holder       Component
Capability   Need         Resource     Evidence
Harm         Milieu       Rule         Authority
Revision     Claim        Time         Residual
```

Identifiers and provenance belong to every inhabitant.  A `Holder` is not a
free-form beneficiary label: it states who makes a claim, bears an obligation,
may act, may refuse, or is said to be affected.  A `Place` is recursive, but
containment never grants authority or transfers evidence automatically.

## 2. One judgment shape

Every theory module implements the same outer interface:

```text
Γ ; question ⊢ subject ⇒ account ▹ residuals
```

- `Γ` is the pinned graph of typed facts and sources;
- `question` names the theory-specific expectation;
- `subject` is an action, composition, Place, or relation under inspection;
- `account` is what the available facts warrant;
- `residuals` are typed missing or conflicting obligations.

The judgment is bidirectional in use.  Synthesis asks what account the subject
supports.  Checking supplies an expected account and returns the residuals
that prevent it.  A module must not manufacture inputs owned by another
module.

## 3. Judgment modules

### Arthur — recursive composition

```text
Γ ⊢ components combine-as combination ▹ compatibility-residuals
```

Records components, recursive technologies, complementarities, and possible
new combinations.  It establishes composability, not coherence or benefit.

### Simondon — concretization and associated milieu

```text
Γ ⊢ combination concretizes-as coherence-account
  ▹ antagonism + corrective-artifice + milieu + recurrence residuals
```

Checks functional synergy, integrated side-effects, and recurrent causality
with an associated milieu.  It can reject an Arthur-valid assembly as an
abstract juxtaposition.

### Cybersyn — viable recursive coordination

```text
Γ ⊢ place coordinates-as viability-account
  ▹ variety + channel + escalation + autonomy-boundary residuals
```

Checks whether observations, decisions, escalation, and local autonomy can
compose across recursive levels.  It does not decide whether the coordinated
purpose is convivial or just.

### Illich — convivial use and dependency

```text
Γ ⊢ action affords conviviality-for holders
  ▹ access + user-control + dependency + monopoly + limit residuals
```

Asks whether people can understand, use, adapt, and refuse the arrangement,
and whether it creates disabling dependency.  Technical coherence does not
discharge these residuals.

### Ostrom — situated governance

```text
Γ ⊢ place governs resource-or-practice
  ▹ boundary + rule-fit + monitoring + conflict + revision + nesting residuals
```

Checks who belongs, who may decide, how rules fit local conditions, how
conflicts and revisions occur, and how governance nests.  A nested Place is
not well governed merely because its parent exists.

### Max-Neef — holder-specific needs and satisfiers

```text
Γ ⊢ action affects need-for holder ⇒ satisfier-account
  ▹ holder-evidence + synergy + inhibition + destruction residuals
```

Keeps needs plural and satisfier effects non-substitutable.  A gain recorded
against one need cannot cancel a harm or inhibited need by arithmetic.

### Lucas — participant knowledge and socially useful alternatives

```text
Γ ⊢ proposal uses participant-knowledge-for alternative
  ▹ participation + alternative-purpose + production-knowledge residuals
```

Checks whether those who know and carry production participate in proposing
alternatives and whether the stated social purpose is inspectable.  This is a
route for inquiry, not a claim that one historical programme supplies a
universal test.

### Mondragón — education, enterprise, federation, and solidarity

```text
Γ ⊢ enterprise participates-in federation ⇒ solidarity-account
  ▹ education + member-authority + capital + federation + maintenance residuals
```

Checks the relations among capability formation, enterprise, member
authority, capital, and federated support.  Legal form or cooperative naming
alone does not inhabit this account.

### AIF/Xiaoxiang — inference and action transition

```text
Γ ; observation ⊢ policy moves phase-from-to ⇒ transition-account
  ▹ observation + belief + selection + enactment + assurance residuals
```

Connects typed turns and observations to belief, selection, action, and
assurance.  It supplies process position, not the action's social warrant.

### Benefit and harm — causal, evidential, holder-qualified

```text
Γ ⊢ action contributes-to outcome-for holder ⇒ benefit-account
  ▹ counterfactual + confirmation + persistence + harm-review residuals
```

Keeps proposed, observed, participant-confirmed, independently observed,
scenario-calculated, and certified standings distinct.  Completion of the
action never proves its downstream effect.

## 4. Composition without collapse

For a subject `a`, the overall account is a labelled product:

```text
Account(a) =
  Arthur(a)
  × Simondon(a)
  × Cybersyn(a)
  × Illich(a)
  × Ostrom(a)
  × MaxNeef(a)
  × Lucas(a)
  × Mondragon(a)
  × AIF(a)
  × BenefitHarm(a)
```

The product is sparse: only questions material to the subject must be opened,
but every omitted material question remains a named gap.  There is no
constructor `allChecksPass -> RightAction`.  The final commitment remains a
holder-qualified decision with its own authority and refusal routes.

Residuals are likewise labelled products, never a count or weighted sum:

```text
Residuals(a) = {module-id -> [typed residual ...]}
```

Evidence may close the residual it addresses.  Passing one module cannot close
another module's residual unless an explicit checked bridge states the exact
correspondence.

## 5. Organizing modes are views, not rival ontologies

The Apollo Commons pillars select transformations over the same typed object:

```text
Education          : encounter -> durable capability
Incubation         : possibility -> viable collective arrangement
Research           : uncertainty -> inspectable knowledge
Design             : need/constraint -> usable artifact or practice
Capital deployment : resources -> authorized maintained action
```

A single action may inhabit several modes.  The mode selects useful questions;
it does not alter facts or certify the transformation.  Other projections may
organize by AIF phase, recursive Place, chronology, causal path, holder,
authority, or open residual.

## 6. Worked typing sketch: newcomer-tour exchange

For `apollo/newcomer-tour-exchange-example`, the existing record supports:

```text
Arthur     ⇒ practice + resource-commitment combination
Ostrom     ⇒ governance question opened; authority and revision partly named
MaxNeef    ⇒ proposed belonging/access satisfiers; affected-holder evidence open
Illich     ⇒ possible convivial participation; coercion/dependency check open
Mondragon  ⇒ education/capital relation suggested; no federation claim
AIF        ⇒ Joe's report enters model phase; no enacted FUTON intervention
Benefit    ⇒ proposed paths only; no certified outcome
```

The absent Simondon or Cybersyn accounts are not failures by default: their
questions become required only if the proposal asserts technical
individualization, self-regulation, or recursive coordination.  This
materiality rule prevents ritualistically running every vocabulary over every
action.

## 7. Checked bridges required before automation

Candidate bridges, each requiring positive and adversarial fixtures:

```text
Simondon.associated-milieu -> Cybersyn.recursive-channel     (not identity)
Cybersyn.autonomy-boundary -> Ostrom.recognized-authority    (not identity)
Illich.user-control        -> Ostrom.revision-right          (not identity)
MaxNeef.satisfier          -> BenefitHarm.proposed-path      (not outcome)
Lucas.participation        -> Illich.user-control            (not entailment)
Mondragon.education        -> Capability.proposed-transition (not persistence)
AIF.enacted                -> BenefitHarm.exposure-event     (not benefit)
```

The parenthetical distinction is part of each bridge's type.  Erasing it is a
type error, not a stylistic simplification.

## 8. Promotion tests

Before a Hazel implementation becomes authoritative:

1. Encode one real action with at least four material modules.
2. Show one module passing while another retains a residual.
3. Show that adding relevant evidence closes exactly one named residual.
4. Plant an invalid cross-module discharge and require rejection.
5. Omit a material module and require a typed gap.
6. Reorder modules and require byte-identical labelled accounts.
7. Project by Place, holder, chronology, and causal path without changing IDs.
8. Have affected holders review the questions attributed to their interests.

The first executable target should extend the existing synthetic
`benefitPath` fixture with one explicit bridge and one refused false identity;
it should not attempt to implement all modules at once.

## Source boundary

This draft composes the already recorded local comparative-source matrix,
right-action carriers, PaperPrinter/Hazel checking discipline, and the
`creativity-commons/nested-places` pattern.  The named traditions remain
routes for source work and participant review.  Their brief judgment families
are design hypotheses, not certified exegeses of those traditions.
