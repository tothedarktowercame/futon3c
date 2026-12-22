# Specification authority by layer

This room prevents one layer's specification from silently becoming another
layer's. Its current declarations are:

- War Machine: Lean is the specification authority; red joins are open work
  within that model, not evidence that FUTON or Triangle Cubed violates it.
- FUTON: JVM invariant records own runtime claims; Hazel projects them.
- Triangle Cubed: participant-recognised contracts are the eventual authority.
  Murch's transcript statement is recorded as `adoption-intent`, making the
  current state `intent-confirmed`. Triangle Cubed is a **use case**: an
  intended deployment context that can supply requirements and observations.
  It is not a retrospective case study, and does not imply acceptance of an
  AIF specification or satisfaction of any FUTON invariant.

Promotion from `use-case` to `case-study` follows the Pudding Prover's
certificate discipline without claiming that a case study is a peradam. It
requires a hashed deployment deposit, a hashed outcome seal, an independent
review bound to both hashes, reviewer distinct from implementer, and recorded
participant consent for the reviewed scope. A missing or mismatched witness is
a typed refusal; prose enthusiasm alone cannot promote the role.

`triangle-cubed-use-case-research.json` is the research-side hierarchical
model. It asks what adoption would require across purpose, population, the
five FUTON control functions, assurance, and tentative AIF correspondences.
Only Murch's adoption intent is source-stated; everything else is explicitly
`research-hypothesis` or `open-question`. The harness refuses a research model
that claims Triangle Cubed specification authority.

`triangle-cubed-dialogue-register.json` records the use case as an already
multiparty inquiry. Murch and Joe have direct statements; Rob's participation
is currently reported by Joe rather than represented by a captured statement
in this room. Supporters, detractors, and potential clients are planned
interview cohorts and are not counted as observations. The interview contract
retains consent scope, provenance, stance, objections, and later corrections;
it preserves disagreement rather than manufacturing consensus.

The attributable register is evidence, not the public model. Hazel projects
aggregate counts only: no identities, exact quotations, or transcript
references. A favourable/unfavourable/mixed ratio is emitted only after at
least three completed interviews; smaller cohorts remain
`insufficient-cohort-for-stance-summary` to reduce accidental disclosure.

Run:

```sh
cd /home/joe/hazel
python3 demo/specification_authority_observe.py 2>/tmp/spec-authority-cert.json |
  OPAMSWITCH=hazel-5.2 opam exec -- ./hazel headless-session - \
  demo/specification-authority-look.ndjson
```

Negative control: copy the manifest, change Triangle Cubed's `current-status`
to `violated`, and run with `--manifest`. The observer must refuse before
emitting a Hazel program because adoption intent is not an accepted contract.
