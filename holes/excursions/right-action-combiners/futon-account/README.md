# Account(FUTON) admission check

From futon3c, run `make check-futon-account` (Python 3.9+ and a built Hazel checkout at `~/hazel`; override with `HAZEL_ROOT=/path/to/hazel`). CI can invoke that target directly. A missing runner, timeout, protocol mismatch, Hazel hole, incorrect control result, or invalid entry is a nonzero exit. This target does not start a JVM, run services, or change any evidence.

[`account.json`](account.json) is the machine-readable slice transferred from the [working account](../../RIGHT-ACTION-FUTON-ACCOUNT-V0.md). For each new transfer, give it a unique subject and a scope, list its material lenses, supply exactly one labelled judgment for each (with its standing and repo-local source file), and name the residuals. Use an empty `close_with` for an open obligation. For closure, point to a uniquely identified receipt for the same subject, scope, and residual, with the required lens and kind. A broad evidence reference in the prose isn't by itself a discharge. Use exact deployment/revision/run scope when entering real receipts; the initial rows identify an account snapshot and have no discharge receipts.

[`check.hz`](check.hz) judges the resulting entries; Python constructs the Hazel input, checks source file existence and headless protocol, and compares the controls. Paths in the data are relative to `holes/excursions/`. The gate doesn't authenticate sources, read the live deployment, decide which lenses are material, or verify the prose against the manifest. Reviewers still own those judgments. In particular, a CI pass means **admissible account with explicit residuals**, not that all the claims were proved.

## Aligned paragraph

In the Emacs review (`M-x right-action-dispatch` → `a`), choose **[Summary]** beside an entry. The same paragraph is available with `python3 check.py --emit-summary Q01/Q04:inbox-zero` from this directory. Each judgement's authored `statement` is a clause without the outer qualifier; the emitter supplies wording from its declared `standing`. A residual's `question` is a dependent question (e.g. “whether …”); an attached `close_with` renders as a proposed discharge, not an established closure. Each rendered clause retains its `lens` or residual `id` address, and Emacs links the prose to that field in the generated Hazel input. The separate `[Arthur: composition]`, `[Cybersyn: escalation]`, etc. badges show the particular `facet` declared by each ledger clause or residual and link to the theory judgment. Prose remains keyboard-navigable without persistent underlining. Hazel checks the facet against a small seed vocabulary for its lens; people still check whether the facet is a good reading of the source. This is not a standardized glyph scheme or a claim that the theory module is implemented.

This is deterministic controlled text, not an attempt to infer prose from arbitrary Hazel or authenticate a claim. Human QA still checks that the authored clause really follows from its source; emitting a paragraph does not run or substitute for the Hazel gate.

## Reuse Cascade Live first

Use the [Cascade Live Hazel workspace](https://zone.hyperreal.enterprises/wip/cascade-live.html#wm-hazel-workspace) to find an existing judgment or witness before adding one. The gate calls futon3c's `scripts/hazel_room.py:run_hazel`, with the Hazel checkout's `hazel` launcher as the engine, for headless replay with a temporary `room.hz` / `ops.ndjson` pair. It does not call the closure-room status writer: “no Hazel program holes” is not “no account residuals”, and the account does not register holder standing.

| Existing room | Reuse boundary |
| --- | --- |
| [Aligned build current](https://zone.hyperreal.enterprises/wip/cascade-live.html#wm-hazel-room-wm-aligned-build-current-v1-hz) and [aligned build witnesses](https://zone.hyperreal.enterprises/wip/cascade-live.html#wm-hazel-room-wm-aligned-build-witnesses-v1-hz) | Cite the pinned holder receipt for Q11, with its denominator and separate runtime gap. Do not recalculate alignment or promote it to Q18 overnight qualification. |
| [Runtime switchboard](https://zone.hyperreal.enterprises/wip/cascade-live.html#wm-hazel-room-wm-runtime-switchboard-v1-hz) and [three-layer runtime progress](https://zone.hyperreal.enterprises/wip/cascade-live.html#wm-hazel-room-wm-three-layer-runtime-progress-v1-hz) | Check the existing carrier and runtime requirements before adding a new residual or fixture. A declared progress model is not an observation of a named overnight run. |
| [No Self-Certification](https://zone.hyperreal.enterprises/wip/cascade-live.html#wm-hazel-room-wm-r9-row-room-hz) | Preserve the row's distinct value check, actual click reachability, and certificate standing. A green account gate is no substitute for any of them. |

The workspace panel is the inventory for these WM models; `rooms.json` is the older closure-room index, not an exhaustive list of the workspace. Do not mirror either as another catalogue. Add an account case only for a missing relation across evidence or judgment boundaries; if the existing room can already answer the question, link it and keep its original standing.

## Controls

Controls cover an open account, equivalent judgement orders, and one explicit cross-module bridge `AIF.enactment → BenefitHarm.exposure`. The synthetic receipt closes exactly `exposure`, not `outcome`. The gate also refuses enactment as outcome, another subject's receipt, another window's receipt, and an omitted declared material lens. These are controls on account transfer, not claims that the remaining promotion tests or modules of the type-theory design are implemented.
