# Inventory: deprecated pre-layered War Machine causal reader

Inventory taken 2026-12-21. The exact deprecation text is in each comment-capable implementation file. JSON, TSV, images, and generated outputs use the named sibling marker so their bytes and readers do not change.

## Canonical and working artefacts

- `futon2/holes/excursions/causal/wm-click-v0.json:1`, with sibling marker `DEPRECATED.md:3`.
- `futon2/holes/excursions/causal/{arrow-locators.edn,wm-click-locators.edn,wm-click-v0.5-locators.edn}:1`.
- `futon2/holes/excursions/causal/arrow-by-run.tsv:1`, with sibling marker `DEPRECATED.md:3`.
- `futon2/holes/excursions/causal/{DP-1-notes.md,receipt.txt}:1`, covered by `DEPRECATED.md:3`.
- `~/storage/c67/wm-causal/wm-click-v0.json:1`, `wm-click-v0.4.1.json:1`, and `wm-click-v0.5-draft.json:1`, with sibling marker `DEPRECATED.md:3`.
- `~/storage/c67/wm-causal/{arrow-locators.edn,wm-click-locators.edn,wm-click-v0.5-locators.edn}:1`.
- `~/storage/c67/wm-causal/arrow-by-run.tsv:1`, with sibling marker `DEPRECATED.md:3`.

## Generated outputs

`~/storage/c67/health/DEPRECATED.md:3` marks these outputs without editing generated text or binary images:

- `wm-chart.jsonl`, `wm-chart-trend.md`, and `wm-main-chain-locators.md`.
- `wm-click-v0.3-2026-12-20.{md,dot,svg,png}`.
- `wm-click-v0.3-2026-12-20-v1.{md,dot,svg,png}`.

The marker applies only to `wm-*`; the eight `circus-*` outputs are explicitly protected by the check.

## Readers

- `futon2/holes/excursions/causal/check.clj:16-17` parses and checks an explicitly supplied old JSON model; its header is line 1.
- `scripts/causal_health.clj:105-107` reads `arrow-by-run.tsv`; lines 205-209 identify and dispatch the deprecated WM branch. Its Circus branch remains current.
- `scripts/wm_chart.clj:100-159` reads the model, locators, TSV, old run records, and writes chart outputs; its header is line 1.
- `src/futon3c/diagramprover/causal/wm_chart.clj:18-109` interprets the historical main chain and certificates; its header is line 1.
- `test/futon3c/diagramprover/causal/wm_chart_test.clj:1-3` requires that historical chart library for regression tests; it does not present it as current.
- `~/storage/c67/wm-causal/check.clj:16-17` is the working-copy model checker; its header is line 1.

Searches of futon2, futon3c, and `~/storage/c67` found no Emacs command and no README that presents the pre-layered model as current. `~/storage/c67/DP-2-design.md:60` is the historical construction design; `DPS-1-diagnostic-spec-design.md:158` explicitly orders this deprecation. `~/storage/c67/DP-4-run-certificates.md:3` names the TSV only to define its historical 31-run sample.
