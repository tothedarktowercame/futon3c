# Right-action shortcode design v0

**Standing:** design probe, not an implemented dispatcher vocabulary.

**Purpose:** explore a mnemonic, colour-supported, recursively composable
interface for the right-action grammar.  The interface should feel closer to
Xiaoxiang and the ※ dispatcher than to a library classification number.

## Sources actually inspected

### APM positive proof grammar

Public preview:
<https://zone.hyperreal.enterprises/wip/apm-grammar-markup-preview/index.html>
(served SHA-256
`9eae5e8f7b40529a279d3765c16f0e79acfd7b36f60330238f2e0623b1d9ad26`).

The preview identifies typed introductions/conclusions, bindings, claims,
goals, cases, closers, calculations, reasons, citations, and numbered tags.
Its source note, `futon6/holes/inkup/grammar/positive-grammar-v0.md`, makes the
more transferable contribution: do not enlarge one flat list.  Factor proof
presentation across seven axes:

`realization × communicative function × argument relation × placement × formal role × profile × evidence`.

### Institutional Grammar 2.0 implementation

`futon3c/src/futon3c/bizmodel/core.clj`, inspected SHA-256
`c5bc25556301e80d155db8f5e9d90196571321af01b0a125e92ddd0f7c08ffee`,
represents:

- regulative statements as `A D I Bdir Bind Cac Cex O`;
- constitutive statements as `E M F P Cac O`;
- nested consequence through `O` (“or else”).

IG 2.0 is therefore one facet language for rules and constitutive statements;
`institution` is not the container for every action record.

### ※ dispatcher

The inspected code table,
`futon4/dev/mojira-codes.json` SHA-256
`5e4df4e39a1492421412fd254b69027c694823754aca78a93933531407553279`,
already composes space-separated codes such as `m p`, `m x p`, `s x p`, and
`f a`.  `futon3c.circus.navigability` treats those as literal graph moves and
distinguishes globally available codes from still-unbuilt context-sensitive
local moves.

## 1. Transfer from proof grammar to action grammar

| APM axis | Right-action analogue | Question |
|---|---|---|
| realization | action standing | Is it desired, proposed, specified, committed, enacted, maintained, retired, or refused? |
| communicative function | pillar / transformation | Is it educating, incubating, researching, designing, or deploying capital? |
| argument relation | socio-technical relation | Does it enable, depend on, constrain, contain, transduce, repair, or harm? |
| placement | recursive Place | At encounter, team, organisation, federation, population, or ecosystem scale? |
| formal role | intervention form | Artifact, practice, institution, resource commitment, condition, or measurement system? |
| profile | holder/horizon profile | For whom, by whom, at what horizon, under which budget and authority? |
| evidence | evidence standing | What source permits the annotation, and who reviewed it? |

As in the proof grammar, changing one axis must not silently change another.
An enacted artifact can remain unsupported as a benefit; a proposed practice
can have excellent evidence that it is merely proposed.

## 2. Small roots, explicit facets

The first shortcode set should be deliberately small.  Words below are ASCII
roots for entry; the UI may render a glyph and colour alongside them.

### Facet selectors

| Root | Facet | Mnemonic |
|---|---|---|
| `p` | Place | place |
| `q` | phase | sequence |
| `f` | intervention form | form |
| `x` | transformation/pillar | transform |
| `r` | relation | relation |
| `n` | normative dimension | norm |
| `h` | holder/authority | holder |
| `e` | evidence standing | evidence |
| `t` | temporal horizon/standing | time |
| `o` | open obligation or refusal | open |

Facet roots introduce values; they are not themselves claims.

### Initial value roots

```text
p me/en/tm/or/fe/po/ec   person, encounter, team, organisation,
                         federation, population, ecosystem
q pe/mo/de/co/ac/ma/ob/le/re
                         perceive, model, deliberate, commit, act,
                         maintain, observe, learn, repair
f ar/pr/in/rc/cn/ms      artifact, practice, institution,
                         resource commitment, enabling condition,
                         measurement system
x ed/ic/rs/ds/cp         education, incubation, research, design,
                         capital deployment
r en/dp/cs/ct/tr/rp/hm   enables, depends, constrains, contains,
                         transduces, repairs, harms
n ca/ne/au/cv/eq/rz/eco  capability, need satisfaction, autonomy,
                         conviviality, equity, resilience, ecology
e de/pp/sp/av/cm/en/ob/pc/io/cf/rf
                         desired, proposed, specified, available,
                         committed, enacted, observed,
                         participant-confirmed, independently-observed,
                         certified, refused
```

These are a seed for usability testing, not a canonical abbreviation table.
In particular `x` retains ※’s familiar relational flavour while selecting a
transformation family in this local grammar; the UI must display the expansion
before execution.

## 3. Composition and nesting

### Flat faceted expression

```text
※ a p or q ac f rc x cp n eq e pp
```

Readable expansion:

> action at organisation level, commit phase, resource commitment, capital
> deployment, equity dimension, proposed standing

Order after `a` is normalized by facet, so entry may follow the user's train of
thought while storage remains deterministic.

### Relation between two records

```text
※ a <source-id> r en <target-id>
```

> source action enables target action

### Nested Place/action

```text
※ a p or [p tm q ac f pr] r ct [p en q ac f pr]
```

> an organisational action contains a team commitment and an encounter-level
> practice

Square brackets denote literal nesting in the proposed language.  They do not
mean that the outer Place owns every inner decision.  Authority and refusal
remain separate `h`/`o` facets.

### Open port

```text
※ a <action-id> o mh
```

> action has an unresolved maintenance-holder obligation

An unresolved port remains visible and blocks promotion where the right-action
grammar requires a holder.

## 4. Visual mnemonic layer

Colour must never be the sole carrier.  Each facet has a glyph, root, and
expanded label:

| Facet | Suggested glyph | Suggested colour family | Always displayed text |
|---|---|---|---|
| Place | `◎` | cyan | `p · Place` |
| phase | `→` | blue | `q · phase` |
| form | `□` | ochre | `f · form` |
| transformation | `✦` | violet | `x · transformation` |
| relation | `↝` | indigo | `r · relation` |
| norm | `◇` | magenta | `n · norm` |
| holder/authority | `♙` | brown | `h · holder` |
| evidence | `✓` | green | `e · evidence` |
| time | `◷` | grey | `t · time` |
| obligation/refusal | `!` | red/orange | `o · open/refusal` |

The Hydra should show facet families first, then values valid in the current
context.  A final preview expands the whole expression before dispatch.

## 5. Why not ACM, MSC, or a direct Toki Pona port

- **ACM/MSC:** useful examples of stable hierarchical browsing and notation,
  but they primarily classify subject matter.  Right-action expressions must
  state relations, holders, evidence, and nesting, not merely locate a topic.
- **Toki Pona:** useful inspiration for a small root vocabulary whose meaning
  becomes specific through composition.  A direct port would falsely suggest
  linguistic and cultural equivalence and would leave authority/evidence
  semantics implicit.  Test “few roots + explicit modifiers”; do not borrow
  words or claim fidelity without a separate language-informed review.
- **APM proof grammar:** the strongest immediate analogue because it already
  separates orthogonal axes and changes the rendered expression without
  pretending the underlying proof role changed.

## 6. Dispatcher contract

A future implementation should:

1. parse only registered facet/value roots;
2. expand and preview before any write or external action;
3. resolve context-sensitive completions from a pinned registry;
4. preserve the expanded typed record, not only the shortcode;
5. reject duplicate facets unless the facet explicitly admits a vector;
6. reject unmatched brackets, unknown nesting, missing action IDs, and
   relations whose endpoints do not exist;
7. keep visual colour/glyph, shortcode, and expanded label mutually checked;
8. emit a receipt containing input, normalized expression, registry digest,
   expansion, result, and refusal reason;
9. provide a no-write “describe this code” path;
10. never infer benefit certification from successful dispatch.

## 7. First usability falsifier

Use ten real action descriptions from Cascade Live and ask two annotators to
encode each with the Hydra, without seeing one another's choices.  Reject or
split a root when:

- it answers more than one facet question;
- the same description repeatedly requires an unregistered concept;
- annotators agree on the code but disagree on its expansion;
- nesting obscures rather than clarifies authority or affected holders;
- the expression cannot round-trip to the same typed record;
- the compressed form saves no time over choosing fields directly.

The first implementation should be a describer/normalizer over fixtures, not a
dispatcher that changes live state.

