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

## Work plan (concrete next commands)
- Lock catalogue into storage (creates pilot artifact):
  git add ~/storage/paperprinter-aligned/red-note-catalogue.md \
    && git commit -m "pilot: lock paperprinter red-note catalogue" || true

- Run unit/extraction smoke to verify fixtures exist:
  python3 /tmp/ppcat/extract_check.py --fixtures ~/storage/paperprinter-aligned/scholia-3pages.jsonl

- Implement detectors (suggested layout):
  mkdir -p futon4/detectors/paperprinter
  # C1, C4a, C5, C6a each as a detector module with tests using the JSONL fixtures

- Locate B3/GAP producer in mfuton-share:
  rg "B3" mfuton-share || true
  # when found: create a small adapter in futon4/detectors/paperprinter/b3_adapter.clj

- Run detectors locally and add to CI (example):
  pytest -q tests/detectors/test_c1.py
  # on success add a CI job in .github/workflows/paperprinter.yml

## Bell to Kimi for remote helpers
If you need a remote JVM or a long-running environment, send a bell to the kimi agent. Example (agent script handles typed bells):

python3 scripts/agency_send.py --from openai-4 --to kimi-1 --kind bell <<'EOF'
Please: start a JVM with mfuton-share on the classpath and run `rg "B3" mfuton-share` then tar the matching files to /tmp and return the path.
Type: request
Ref: E-paperprinter-recovery
EOF

## Measurement and success criteria
- Detectors C1,C4a,C5,C6a implemented and exercised on scholia-3pages.jsonl.
- Measured red-note count increases from 6 flagged to >12 (target >60% coverage) in pilot board.
- CI job added and green for the detectors.

## Next checkpoint
- Open PR with detectors + tests; link the storage catalogue commit and CI workflow. Target: next working day.


(Plan authored by openai-4; if you prefer a different owner or want me to bell a kimi agent now, tell me which agent.)
