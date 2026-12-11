# E-paperprinter-full-run — produce aligned proofs and improve printing in batches

**Status:** DEFERRED — instructions handed off 2026-12-11 at Joe's direction; full run not started.

**Predecessor:** [E-paperprinter-recovery](E-paperprinter-recovery.md), closed after Joe accepted the [ten-page pilot](https://zone.hyperreal.enterprises/wip/paperprinter-aligned/pilot10/). The published pilot was built from mfuton-share `ea428664a51eae7b34f16eca77a5751e59d5bdb6` (`pilot/p3-good`) with robformat-8; see futon3c `7fbef92aa` for the publication record. This is pilot evidence, not a corpus or prospective holdout result.

## Before starting

Record the intended full-run page/module manifest, the exact printer and Lean source revisions, the typed proof export and library/goal-value inputs, and the output/staging location. The pilot pins are examples, not a decision about the full-run inputs. Specify how the checker will use and verify the same manifest and input pins: its current `pilot_pages.json` names ten pages, and its cached base index is looked up by SHA. Do not mistake an old ten-page index for coverage of the full set. No full manifest, tool changes, corpus render, or job dispatch is authorized by this handoff alone.

## 1. Produce one aligned reference page per job

Use `~/storage/paperprinter-aligned/pilot10/source/PAGE-PACKET.md`, the packet actually used for the pilot. Replace its historical `b15bbe463` / robformat-7 paths with the selected inputs. Worked row maps are `EXAMPLE-b94J02.py` (one declaration) and `EXAMPLE-a94A01.py` (several declarations selected by `decl`) in the same directory. The latest pilot examples, checks, and source snapshots are under `~/storage/paperprinter-aligned/pilot10/staging-ea428664a/`. The shared method is recorded in `futon3/library/math-informalisation/lean-route-is-the-page-route.flexiarg`.

1. Give the author the pinned `Main.lean`, problem statement, harvested informal solution, and printer JSONL with sentence sites (`MFUTON_SENTENCE_SITES=1` with `statement_dump`). Keep the exact printer source snapshots referenced by the site's line numbers.
2. Write a row map with the Lean line range, the matching printer step indices, and an informal explanation following **Lean's** proof. Account for every step of every declaration once, including silent steps. The harvested solution is a comparison, not the reference for what the printer should say.
3. Write red `defect` scholia only for misleading or missing content in the pinned printed proof; quote the passage or locate the omission and say what Lean actually does. Use `blackbox` (blue) for cited lemma content, `divergence` (amber) for a different harvested route, and `encoding` (violet) for differences between the problem and the formal statement. Deliver a separate red-note list with Lean line, printed words or omission, and the C1–C8 category from `~/storage/paperprinter-aligned/red-note-catalogue.md`.
4. On the staged page, run `covcheck.py` and require `COVERAGE OK`; read `rowcheck.py`'s listing against `Main.lean`, including the red-note line references; run `build_aligned.py PAGE.py PAGE.html` from a writable staging cwd and require **zero failed cells**. Coverage alone missed rows placed beside the wrong Lean lines in the pilot. Deliver row map, notes, HTML, check outputs, and start/finish times. Keep the initial HTML and records as the before version when a fix is accepted.

The historical packet, checks, and examples are in `~/storage/paperprinter-aligned/pilot10/source/`. See [the pilot job log](E-paperprinter-recovery.md#ten-page-pilot-aligned-pages-p5-cost-from-2026-12-10) for why the row-alignment listing became mandatory.

## 2. Check printer fixes with push–pull batching

The [original specification](E-paperprinter-recovery.md#push-pull-batching-of-checks-joe-2026-12-10) is adapted from Xu, Meng, Lin, and Tan, *PISCES* (ICPP 2025); local copy `~/storage/paperprinter-aligned/refs/pisces-icpp25-3754598.3754650.pdf`. The pilot implementation in mfuton-share is `agent-skills/lean/pilot-check.sh`, backed by `src/mfuton/lean/blueprint_render/pilot_check.py`. Run from the selected mfuton-share worktree. These are the existing pilot commands, not yet a full-set gate:

```sh
agent-skills/lean/pilot-check.sh index BASE_SHA
agent-skills/lean/pilot-check.sh check BASE_SHA CANDIDATE_SHA
agent-skills/lean/pilot-check.sh batch BASE_SHA INTEGRATED_SHA
```

- **Index once for the batch base.** Render all pages in scope at the base and record which Python lines ran and which data files each page opened. The pilot stores coverage, records, and index metadata under `~/storage/paperprinter-aligned/pilot-index/<sha>/`.
- **Push for candidate feedback.** Map changed lines back to the base, match changed data paths, and use the union of affected pages, rendering each once per check. For touched lines with no line-coverage event, the pilot also considers the nearest executed lines on either side. It pulls instead when the selected set reaches half the pages or a change falls outside the paths it can classify; a change that runs on every page also pulls. Push is for fast feedback, not the merge gate.
- **Pull once on the combined batch before merging.** `batch` always renders every indexed page once and diffs the proof texts against the base. Inspect render failures and all unexpected diffs; the current `check`/`batch` commands can report `<render>` failures and still exit zero. Review intended changes against Lean and the exact red-note rows; a delta-only pass does not clear unchanged catalogue items. Rebuild and verify the affected alignment pages before publication, keeping the before versions.

## Follow-on: InkUp (deferred)

[PaperPrinter's relation to InkUp](E-paperprinter-game.md#relation-to-inkup) describes the division of work: PaperPrinter makes the Lean proof readable and traceable; InkUp can then use that record to plan what a particular reader needs explained and at what level of detail. For a coordinated handoff, keep the accepted aligned pages and scholia together with their pinned Lean, typed proof inputs, and printer records so InkUp can cite the same steps and distinguish printer defects from exposition choices.

- [InkUp design and promotion gates](../../../futon6/holes/I-inkup-presentation-exotype.md) and [automation programme](../../../futon6/holes/inkup/grammar/automation-programme-2026-11-23.md) are the starting documents. The [pilot wrap-up](../../../../storage/futon6/inkup/PILOT-WRAPUP-2026-11-24.md) records what was tried, what remains undone, and a proposed next test.
- [M-reader-clear](../../../futon6/holes/M-reader-clear.md) is the separate reading-quality mission spun out of the pilot. It is not a restart of InkUp's telling-generation work.

Linkage only, per Joe on 2026-12-11: neither this handoff nor the launch of the PaperPrinter full run starts InkUp. Choose the InkUp scope and the accepted PaperPrinter inputs together when Joe reopens it.
