# DiagramProver causal specifications

The current War Machine diagnostic specification is [`aligned/`](aligned/): its model, adoption order, source roles, Lean coverage, variable locators, checker, evaluator, adapter, and renderer implement the A0–A5 lifecycle design.

The Circus model (`circus-pattern-loop-v0.*`) remains current for interactive REPL diagnostics and is not deprecated.

The pre-layered `wm-click-v0*` model, arrow locators, per-run survey, causal-health WM branch, and WM chart are reference readers for historical records only. Their canonical data artefacts live in `futon2/holes/excursions/causal/` and carry a sibling `DEPRECATED.md`; nothing was deleted.

## Inventory of the pre-layered reader

| Artefact or reader | Location | Role |
|---|---|---|
| Model JSON, locator EDN, per-run TSV | `futon2/holes/excursions/causal/` | Historical model and 31-run survey |
| Working/report copies | `~/storage/c67/wm-causal/` | Historical model drafts, locators, and survey |
| Health outputs | `~/storage/c67/health/wm-*` | Historical reports, pictures, and chart rows |
| WM branch | `scripts/causal_health.clj` (`materialize-wm`, WM dispatch) | Loads `arrow-by-run.tsv` beside the locator path |
| Chart entry | `scripts/wm_chart.clj` | Loads model, locators, TSV, and old run records |
| Chart library | `src/futon3c/diagramprover/causal/wm_chart.clj` | Main-chain and certificate interpretation for the old chart |
| Model checker | `futon2/holes/excursions/causal/check.clj` | Reads an explicitly supplied old model JSON |

No README, note, or Emacs command found in the searched futon2/futon3c trees presents the old model as current. `~/storage/c67/DP-2-design.md` documents its original construction; `DPS-1-diagnostic-spec-design.md` explicitly supersedes it.
