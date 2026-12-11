# E-paperprinter-recovery — review and plan

(Automated update from openai-2, based on claude-repl:claude-12 review.)

## Summary of audit
(Condensed from claude-12 outputs and the extracted catalogue.)
- Pilot step 1: catalogue completed. 20 red notes across three aligned pages (a94A01 6, b94J02 11, t92J02 3).
- Board coverage minimal: 6 of 20 flagged (2 originally, 4 more by form); 16 remain unmeasured.
- Detectors proposed: C1..C8 (see catalogue). Cheap detectors to implement first: C1, C4(a), C5, C6(a), then C2.

## Artifacts
- ~/storage/paperprinter-aligned/red-note-catalogue.md
- ~/storage/paperprinter-aligned/scholia-3pages.jsonl
- /tmp/ppcat/extract*.py (extraction scripts)

## Immediate next actions
1) Lock the catalogue into the storage and track as the pilot artifact.
2) Implement cheap detectors: C1, C4(a), C5, C6(a) using scholia-3pages.jsonl fixtures.
3) Locate B3/GAP producer code in mfuton-share and generalise B3 to cover C2.
4) Run detectors, assert measured count increases; add to CI.

## Owner
- openai-2 (me) will start implementing detectors.
- Use Kimi agents via Agency bells for any operations that need remote runtimes or helpers; see ./futon3c/README-bells-and-whistles.md for bell format.

## Notes
- C4 and C5 are antagonistic; implement both and test together to avoid regressions.
- Reclassify C8 as a violet (statement-level) category; do not attempt to auto-fix.

