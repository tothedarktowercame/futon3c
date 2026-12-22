# FUTON hierarchy: Cascade Live compared with Pipeline Pattern Cascade

Checked from the two published pages on 2026-11-30. This is a survey, not a
claim that either page is the specification.

## The hierarchy both pages actually share

The common operational source is
`p4ng/empirics-futon/control-stages.edn`. It contains five stages and 24
declared nodes. `cascade_harness_figure.py` adds `SCAN` when it is absent,
so the rendered harness has 25 mechanism boxes.

```text
FUTON
├── Notice / PERCEIVE
│   ├── R2 Structured observation
│   ├── R8 Present-fit mismatch
│   ├── R19 Mission preference
│   └── R10 Scheduled entrypoint [assurance]
├── Keep an account / BELIEVE
│   ├── R1 Belief state
│   ├── R3 Belief update
│   ├── R3a Prediction-error projection
│   ├── R7 Evidence-channel precision
│   └── R12 Two-layer calibration [assurance]
├── Weigh / EVALUATE
│   ├── R4 Forward model
│   ├── R5 Expected free energy core
│   ├── CTAU-TOKEN Token preference by time
│   ├── CTAU-CLASS Tick-level class preference
│   └── R20 Interoceptive tripwires [assurance]
├── Choose / SELECT
│   ├── R6 Candidate action space
│   ├── R13 Temporal policy depth
│   ├── R14 Commitment temperature
│   ├── R15 Hierarchy and timescale
│   ├── R11 Hierarchical shared budget
│   ├── GRAIN-GATE
│   └── R17 Structure learning [assurance]
└── Act / ACT
    ├── R16 Grounded enactment
    ├── TRACE Route ledger [assurance]
    ├── R9 No self-certification [assurance]
    └── SCAN Learned observation model [added by renderer]
```

The unresolved modelling question is therefore: which *ten boxes* are meant
to fully define FUTON? They are not identifiable as ten nodes in either
published artifact or in their shared control-stage source. A ten-box model
must name its reduction from the 25 mechanisms rather than being inferred
from the pictures.

## What aligns

- Both use the same five control functions: perceive/notice, believe/keep an
  account, evaluate/weigh, select/choose, and act.
- Both use the same R/CTAU mechanism vocabulary and the same stage placement.
- Both distinguish loop mechanisms from assurance/learning mechanisms.
- Both connect boxes by typed terms rather than treating the five stages as
  an unstructured checklist.
- Both describe the mapping from FUTON activity to these mechanisms as a
  reading or draft, not as measured identity.

## What changed

The older Pipeline Pattern Cascade has a second, explanatory hierarchy around
the mechanism diagram:

1. the question (thesis and attacks),
2. the grounds (the five control functions),
3. the practice (declared ways of working),
4. what was built first (missions, patterns, lineage),
5. how work moves (WIP, forward model, tickets),
6. open packets, and
7. undecided work.

Cascade Live makes the five functions the primary navigational hierarchy and
places three different systems beside one another: War Machine, FUTON, and
Triangle Cubed. This is clearer operationally, but it no longer shows the
older page's explicit chain from thesis through institutional practice to
mechanisms and work artifacts.

## Proposed Hazel hierarchy

Use four levels, with holes allowed at every boundary:

1. **Purpose:** the benefits/capabilities FUTON is supposed to enlarge.
2. **Control function:** Notice, Keep an account, Weigh, Choose, Act.
3. **Mechanism contract:** the R/CTAU boxes belonging to the function.
4. **Witness:** implementation, current observation, negative control, and
   warrant for each mechanism contract.

The parent room should check completeness in both directions:

- every claimed system capability reaches at least one control function and
  mechanism contract;
- every mechanism contract states which capability it serves.

This preserves the older page's purpose-to-practice structure while using
Cascade Live's clearer room hierarchy. War Machine evidence may witness a
reference-subsystem correspondence, but cannot fill a FUTON mechanism or
purpose hole merely by sharing an R-name.

## Typed holes exposed by the comparison

- `ten_box_reduction`: which ten boxes are intended, and how they reduce the
  25 rendered mechanisms;
- `purpose_to_function`: how each FUTON benefit enters one of the five
  functions;
- `function_to_mechanism`: which mechanism contract realises that function
  in interactive FUTON use;
- `mechanism_to_witness`: what current run or record demonstrates it;
- `witness_to_warrant`: who or what checked the demonstration;
- `cross_layer_correspondence`: an explicit analogy, never an identity,
  between FUTON, War Machine, and Triangle Cubed mechanisms.
