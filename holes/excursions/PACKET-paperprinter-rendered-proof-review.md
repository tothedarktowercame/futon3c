# PaperPrinter rendered-proof review packet

Use this for a new or revised aligned page, or a review task that claims a
rendered proof is faithful. It is a content check, not a request to rerender,
rewrite the proof, broaden a task's scope, or upgrade A1–A7/A8 status.

1. **Pin what you read.** Record the exact staged or published HTML path and
   SHA-256, pinned `Main.lean` commit/path, and the record pin if supplied.
   Open the actual rendered HTML (including formulas, not just prose or a
   source row listing). Read the PaperPrinter column against Lean **before**
   consulting the informal column, author summary, or existing scholia.
2. **Check the first substantive claim of each declaration early**, then
   read every in-scope claim and its reason, witness, citation and closer.
   Restate what Lean is trying to prove at that point. Compare both sides
   of equations, objects and coercions, hypotheses, and names in scope.
   A printed self-equality is a finding if Lean's sides differ; it is not
   inherently wrong when Lean really closes by reflexivity. Ask whether
   each reason proves that claim or just repeats an opaque rationale. A
   correct informal column does not repair a wrong PaperPrinter column.
3. **Audit in both directions.** For every visible `[gap …]`, record its
   declaration/row/site, rendered text and a specific same-row red scholium
   or a reasoned disposition (e.g. duplicate evidence for a named finding).
   Separately look for false or missing content *without* a marker. Every
   confirmed defect needs a specific same-row scholium and a ledger match.
   Counting notes, zero failed cells, and site coverage are not these checks.
4. **Leave a review receipt.** Name the scope and rows read, give at least
   one explicit `HTML row/site → pinned Lean lines → printed vs expected`
   comparison for each declaration in scope, and include marker dispositions
   and findings. `CHANGES REQUIRED` if a defect is unaccounted for or an
   annotation is wrong; `BLOCKED` if the required HTML or Lean is missing or
   the review is incomplete. A page may pass an *annotation* review with
   correctly disclosed printer defects; it is not printer-clear. For a
   checker-only or process-only task, say exactly what the limited verdict
   covers; do not imply that a page was read. Put the receipt path or a
   concise reproducible row observation in the scheduler evidence field.
