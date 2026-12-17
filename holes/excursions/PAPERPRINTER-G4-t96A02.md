# PaperPrinter: t96A02, one omitted proof argument

**Status (2026-12-17): fixed on the existing `mfuton-share` integration producer; fresh, site-specific removal control passed.** No new producer rule, live release change or historical census rewrite. This is not a verdict on the other sites counted in the same gap type.

## Site and cause

The R5 board's `H_G4_ARGUMENT_PROOF_NOT_PRINTED | theorem_no_step | argument_of_parent_reason_unprinted` row counts 19,827 places across 356 pages. One place is `D03-00057-00012` in `R5-2c375a1/rows/t96A02.holes.tsv`: node 57, `one_ne_zero`, in `t96A02_wedge_fixed_point_of_lefschetz`. The source (`problems/t96A02/lean/Main.lean:43–49`) applies `fixedPointOfNonzeroLefschetz` to the finite-polyhedron lemma, `f`, `(hL f)` and `one_ne_zero`. The R5 sentence kept the numbered hypothesis and cited lemma but did not state the nonzero side condition. In ordinary prose: the Lefschetz number is 1 by hypothesis, hence nonzero; the finite-polyhedron lemma supplies the other premise of the fixed-point theorem.

On integration `3325d786b0c52f51087ec2d3ef999502d5ee3bd5`, the application had no available telescope in the producer's library lookup (`None`), and the ordinary argument scan returned no candidates. The typed spine still contains `one_ne_zero` with default binder info and `is_proof=True`. The existing fallback from the `arg-proofs` work (`2d627ec7e`, already in this integration history) admits it with inferred proposition head `Ne`: `src/mfuton/lean/blueprint_render/paper_walk.py:4769–4785,4956–4971`. The fresh output prints `where \\( 1 \\neq 0\\) by …{one_ne_zero}` on the closing sentence. The checker reviews the named reason rather than dropping or reclassifying a marker by fiat (`roomlib.py:1105–1108,1794–1808,1923–1927`).

## Matched replay

Both arms ran `mfuton.lean.blueprint_render.statement_dump` on all four declarations of `problems.t96A02.lean.Main` with the same retained census-6 typed export (`codex4-r4/data/tmp/apm-proofs-typed`, module `Main.py` SHA-256 `79a03fb35c64fb81e4e028d53f240c0a3f29e35e4e23070cee3db1dddfb0826c`), robformat-9 library and goal-value index `apm-library-goal-values-1`. Lean input from `736c6f3f19c27cf4fe47ac2440aed86590774e12` was byte-identical for this module to `bcdbf5832090f525d3ee89d45bca72c64024d09e` (SHA-256 `cd7dd3b2108887f5ebac76430b9551607697f8e078b845bc604e33aa1522e088`). Neither arm reported a proof error. Only the off process substituted `ApmPaperPrinter._untyped_head_proof_arguments_enabled = staticmethod(lambda: False)`.

| Arm | Result at node 57 |
| --- | --- |
| Fallback off | The target closing sentence equals the archived R5 closing sentence; `argument_of_parent_reason_unprinted` → `H_G4_ARGUMENT_PROOF_NOT_PRINTED`. |
| Fallback on (stock) | The sentence explicitly states `1 ≠ 0`; `named_by_a_step` → `P_REASON_OF_PARENT_STEP`. |

The scratch walk comparator removed only transient NUL-delimited sentence-site IDs. Instrumented and plain walks then agreed for each declaration in both arms; the target closer also matched the raw producer record exactly after removing its leading debug ID. Outcomes above are from the Python room evaluator (`roomlib.py` SHA-256 `5e37a3b8c69c8b65722f807273bc9a86cc0570f76607866322d2b38955c7db3a`, matching the R5 manifest prefix), not an independent Hazel run or publication QC.

Raw records, traces, walks and room outputs: `/home/joe/storage/paperprinter-aligned/g4-t96A02.WrvIQ3/`. Stock `on.records.jsonl`: `120f0842b3febe1b6f445eac615754b5f5be99cfe196f0a07c88680bbb5e4f36`; control `off.records.jsonl`: `5cedc13150797d9a114b58d50d32fcbbe95a94f12044a82853f89a7ea56c6df6`. Evidence: `e-035db0a3-764d-4779-853f-e5209ced3280`.
