# ppq checkpoint, 2026-12-19 22:57 UTC: paused for Codex

Both queues are stopped (`target 0`); nothing is running.

## State

- **ppq (gap repair):** 624 items done, 128 held (30,685 places), 48 split, 0 ready.
  - 557 fixes recorded: 481 merged into `ppq/integration-2` (head dd55e0761,
    worktree `~/worktrees/mfuton-share/ppq-integration-2`), 76 PENDING (not yet merged).
  - 916 seat runs.
- **Checkpoint 1** (base 5ffb3ba77 vs 0983223a7, 39 pages, frozen checker r1 + instance answers):
  holes 26,512 → 20,307, gap marks 1,337 → 827, 0 proof errors, no page that a fix named rose.
  Rises: readings to write +532, uncited premises +150, case splits +33, folded closers +14.
  Data: `~/storage/paperprinter-queue/checkpoint-1/compare.out`.
- **prose-to-hole:** 233 done, 1 held; queue drained. Aggregation into
  futon2 `holes/excursions/E-prose-to-hole.md` not yet done for the later rounds.
- Claude weekly usage at pause: 48%.

## Resume with Codex

1. `python3 scripts/ppq.py integrate` to merge the 76 pending fixes (conflicts requeue as REBASE).
2. Triage the 128 held items (`ppq.py status`, read each run's result): requeue the ones a
   later fix or the frozen checker has settled; leave real design questions for Joe.
3. Queue one bundle for the checkpoint-1 rises (premises, case splits, folded closers) and a
   readings batch for the +532 "reading to write" rows.
4. Switch seats to Codex: `ppq.py target 24 --cores-per-item 2 --mint codex:<model>` (check the seat model is Sol, not
   Astra); token accounting reads `~/.codex/sessions`. Untested with Codex seats: run one item
   first.
5. Set `checkpoint_at` / `checkpoint_usage_pct`
   (the usage trigger reads Claude's figure only).
6. When everything is fixed: one corpus render at the integration head with the frozen
   checker r1 and instance answers, then re-read and realign (InkUp pass).
