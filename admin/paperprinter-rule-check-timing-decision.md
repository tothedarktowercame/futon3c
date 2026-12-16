# PaperPrinter incremental rule-check timing decision

Date: 2026-12-16
Author: Codex-33, acting for PaperPrinter QC operations
Mission: paperprinter-alignment-second-half

Decision: retain the existing `rule_checks.py` as the operative checker and add an append-only
JSONL timing sidecar. Every uncached `(record, rule)` evaluation writes a `start` event before
execution and a `finish` event after execution; cached verdicts write a labelled `finish` event.
The finish event records elapsed seconds, outcome class, and hit count. Shared identity fields are
module, declaration, rule, shard path, and PID.

Failure jurisdiction: the timing sidecar is copied into the immutable run rows on success and into
the page failure bundle on failure. An unmatched `start` event identifies the rule active during
abrupt termination. The sidecar is diagnostic evidence only and does not replace rule verdicts,
the `.rules` totals, or acceptance gates.

Reason: the recorded `a97J03` run emitted findings and then spent more than seventeen minutes in a
later rule without durable per-rule attribution. Aggregate timings were printed only after a shard
completed, so the failure path erased the evidence needed to improve the checker.
