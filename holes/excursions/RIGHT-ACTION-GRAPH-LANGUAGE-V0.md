# Right-action graph language v0

**Standing:** design object and graphical contract, not an implemented renderer,
Hazel theorem, empirical p(bloom) estimate, or proof that an action is right.

**Reference:** Carroll, Madhavapeddy, and Omar, *Bidirectional Type Slicing*,
arXiv:2607.12197v1.  Inspected PDF SHA-256:
`8281ad9feeafa487a16a91df1c16c8c6a510940416e74b1047a7661c69de1e8a`.

The transfer is structural.  Type slicing selects the part of a program
sufficient to explain a queried part of its type; it does not establish our
social or causal claims.  The right-action graph selects the sourced
construction sufficient to explain a queried capability, gap, or outcome
claim.  Everything outside that explanation remains present but folded.

## 1. Sentence and graph are two projections of one object

```text
Γ ; question ⊢ subject ⇒ account ▹ residuals
```

The sentence is the compact textual projection.  The graph projection has one
focus, a sufficient slice, folded context, and typed residuals.  Moving between
the two projections must preserve stable identifiers, source revisions, and
the distinction between constructed, checked, observed, and certified.

## 2. Visible marks

| Mark | Meaning | Required data |
|---|---|---|
| rounded node | inhabited component, action, capability, or account | id, type, standing, source |
| hollow node | typed hole: a component required but not supplied | id, expected type, introduced-by |
| red bracket | residual: evidence or obligation preventing the queried account | id, module, expected evidence |
| small square | exact query focus | query id and expected type |
| folded lozenge | context omitted from the current sufficient slice | count and unfold target |
| double outline | proof/check receipt exists | checker id, input digest, receipt digest |
| clock notch | observed at a pinned revision | observation/event id and time |

Colour may distinguish modules, but shape and text carry every semantic
distinction.  Node area, edge width, and colour intensity never encode benefit
magnitude or probability unless an explicit scale and empirical standing are
shown.

## 3. Typed edges

```text
component  --combines-with--> component
component  --constructs-----> capability
capability --enables--------> action
action     --contributes-to-> outcome claim
evidence   --supports-------> claim
evidence   --refutes--------> claim
hole       --required-by----> construction
revision   --refines--------> revision
account    --leaves---------> residual
```

Each semantic edge names its source and target ids, relation type, standing,
and provenance.  Spatial proximity is never a relation.  A prospective edge
cannot silently become observed merely because its endpoints are inhabited.

## 4. Bidirectional slices

**Synthesis slice:** select a construction and ask which capability or account
it supports.  Show the minimal known sourced subgraph sufficient for that
answer; fold unrelated context.

**Analysis slice:** select an expected capability or benefit account and ask
what enforces it.  Show the components and evidence required by the expectation
and expose every missing input as a typed hole or residual.

**Error slice:** when a claimed account cannot type-check, show both the
construction fragment and contextual expectation needed to reproduce the
conflict.  Do not point only at the last missing node.

Refining a query must monotonically reduce or retain its visible sufficient
slice.  If refinement switches to an unrelated branch, the UI must say that
the focus changed rather than presenting the jump as progressive disclosure.

## 5. Construction space and improvement

A construction graph has an explicit neighbourhood relation.  A neighbour is
created by one declared operation, for example:

```text
add-component | remove-component | replace-component
close-hole | refine-evidence | change-scale | change-coordination
```

Terms used by the viewer:

- **incomplete:** at least one material typed hole or residual remains;
- **terminal under O:** no operation in the declared operation set `O` yields
  an admissible neighbour;
- **locally maximal for q under O:** admissible neighbours exist, but none
  improves the selected query `q`;
- **dominated for q:** an admissible neighbour improves `q` without worsening
  any declared non-compensable harm boundary;
- **unresolved:** comparison lacks an assumption, observation, authority, or
  harm relation needed to decide the preceding classifications.

Terminal is therefore relative to a declared grammar, and local maximum is
relative to both a query and a neighbourhood.  Neither means socially optimal.

## 6. The current 44% synthetic construction

Pinned executable inputs:

```text
population=100, coordination=50, technology=evidence, shock=35
```

Current local result:

```text
p(bloom)=0.4375, mixed=0.5000, p(doom)=0.0625
```

Under the existing finite-grid one-coordinate neighbourhood, this construction
is neither terminal nor locally maximal for synthetic p(bloom).  Directly
computed improving neighbours include:

```text
population=25       -> p(bloom)=0.6000
population=500      -> p(bloom)=0.4437
technology=stewarded -> p(bloom)=0.7750
shock=0             -> p(bloom)=0.9000
```

These are assumption-space neighbours, not recommended real interventions.
In particular, population and shock are not ordinary controllable components.
The graph must render them as context/assumption changes until a sourced action
explains how an intervention could change them.

The default query slice should therefore show:

```text
trace + public evidence ──constructs──> collective capacity
              │                              │
              ├── [HOLE: funded care]        ├──> bloom 43.75% (synthetic)
              └── [RESIDUAL: shock buffer]   ├──> mixed 50.00%
                                             └──> doom 6.25%
```

Selecting `mixed` expands the failed need-holder coordinates and the assumptions
that placed them below the floor.  Selecting a hole runs an analysis query:
“what components, authorities, and evidence would be required to close this?”

## 7. Direct probes for a Capacity Herd renderer

1. Every visible semantic node has one stable id and one label.
2. Every semantic edge has declared source, target, type, standing, and source.
3. Selecting a query highlights a reproducible sufficient slice.
4. Refining the query never adds unrelated visible information.
5. Hiding one required component makes the claimed account refuse or exposes a
   hole; it cannot leave the visual conclusion unchanged.
6. “Terminal” is refused when any admissible neighbour exists.
7. “Local maximum” is refused when an admissible improving neighbour exists.
8. A synthetic probability cannot acquire empirical or forecast standing.
9. A prospective edge cannot close an observed-evidence residual.
10. Folded context remains countable and recoverable.

The first implementation should use the current finite scenario catalogue as
a fixture, draw the 44% construction and its four improving neighbours, and
plant one missing-neighbour mutation.  It should not alter the published page
until the graph contract and direct probes pass independently.
