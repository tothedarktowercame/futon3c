# Adversarial statement review: PROTOCOL-paperprinter-alignment-v1

Reviewer: claude-13 (PaperPrinter campaign). Date: 2026-12-14.
Verdict: **CHANGES REQUIRED.**

What I checked (read-only, this turn): the census-7 records
(`~/storage/paperprinter-aligned/campaign/census-7-8947dcc9b/records/*.records.jsonl`),
`census-7-8947dcc9b/render.sh`, `units/int-b4/camp.sh`, `units/int-b4/README.md`,
`reread-1/pending-recheck.tsv`, `reread-1/tally.txt` and the `reread-1/` page files. Not
checked: the internal fields of the Alignment artifacts (`full-run-ea428664a/source/*.py`,
`*.covcheck.txt`, `*-run.md`, `checks/*`, `red-note-catalogue.md`). I saw that these exist;
codex-17 has to confirm their fields. No renders, tests or code changes were made.

## 1. Named terms vs suppliers

Confirmed:
- **R fields.** Census-7 rows have `declaration`, `error`, `proof_error`, `proof`,
  `r1_term_facts_unprinted`, `steps.sites`, `steps.transport_facts` and
  `steps.unowned_transport_facts`. They also have `walk_exhausted`, which supplies A2's
  "no exhausted walk" but is missing from R's list.
- **U** is supplied by `units/<unit>.md` (the packet), `units/<unit>/` (cause.md,
  changed-lines.md, tests) and the unit's entry in `units/batchN-queue.md`.
- **B** is supplied by `units/int-bN/` (README.md, `camp.sh`, `camp9a*.out`,
  `camp9a-bN.fail`, `census7-vs-6.txt`, `zero-page-diff.*`).

Unsupplied or wrongly supplied. There are four, plus the missing R field:

**(T1) The render environment E is missing, so (H, L) does not determine R.**
`census-7-8947dcc9b/render.sh` also takes these inputs:
- `--library /home/joe/storage/apm-endgame/library/apm-library-decls-robformat-9`;
- `MFUTON_TYPED_GOAL_VALUES=/home/joe/storage/apm-endgame/library/apm-library-goal-values-1`;
- `MFUTON_SENTENCE_SITES=1`;
- `--proof-timeout 300` and the process `timeout 1800`;
- the typed export `/home/joe/worktrees/mfuton-share/codex4-r4/data/tmp/apm-proofs-typed`;
- the interpreter `/home/joe/.venvs/mfuton314/bin/python`.

The campaign tests (`units/int-b4/camp.sh`) use the library `apm-library-decls-robformat-9a`,
so the census and the tests already run in different environments.

Exact edit. Add to the term table:

    | `E` | render environment of `R` | library directory and SHA-256 of its index, goal-values directory and hash, typed-export path and hash, env flags (`MFUTON_SENTENCE_SITES`, …), proof and process timeouts, interpreter path; all recorded in the render receipt |

Then replace "accepted at `(H,L)`" with "accepted at `(H,L,E)`" in THEOREM ¶1, A1 ("record
clean `H`, exact `L`, `E`, …"), A8 ("printer/Lean/environment pins") and G7 ("census commit
equals `B` and census environment equals the recorded `E`").

**(T2) H supplier for a census rendered from an archive export.** The census renders from a
`git archive` export (`/home/joe/worktrees/mfuton-share/census-8947dcc9b`), not from a git
tree, so `git rev-parse HEAD` and the clean-tree check do not apply there. Exact edit to the H
supplier: "`git rev-parse HEAD` and a clean-tree result; or, for an archive export, the SHA
exported plus a SHA-256 manifest of the exported tree, written at export time; recorded in the
render receipt."

**(T3) "last admitted printer epoch" (THEOREM ¶3) names no record.** FAILURES says 7800426b3
is not admitted, but nothing says which epoch is. Exact edit: "…may continue at its last
admitted printer epoch `(H,E)`, recorded in `<path>`; current value: `<sha>`". codex-17 fills
in both; presumably the full-run printer behind `full-run-ea428664a`.

**(T4) The four sets `active`, `next`, `cleanup` and `blocked` (Scheduling 1) have no file.**
Exact edit: "Alignment publishes four sets … in `<path>`, one line per page: set, page,
printer pin, updated-at (UTC). PaperPrinter reads this file before every dispatch." codex-17
chooses the path.

**(T5) R's field list omits `walk_exhausted`.** Exact edit: add `walk_exhausted` to R's
supplier list, and have A2's PASS read "`walk_exhausted=false`".

**(Q-supplier) The ledger has no machine reader field.** `pending-recheck.tsv` has six columns
(`unit batch page declaration site expected`). Who read a row exists only as free text ("claude-13
read", "seat-labelled"), and there is no row id. Exact edit to Scheduling 2: "the ledger gains
the columns `row_id`, `reader` (`claude-13` | `seat:<id>` | `codex-17` | …) and `status`
(`open` | `b5` | `b6` | `fixed` | `guard` | `weak` | `held`); A6 and G5 read `reader`."

## 2. Checks that lack an executable supplier or expected verdict

Every CHECK line needs the form `command: … ; expected: …`. A8 depends on this, because it
re-runs A1–A7 "from their immutable inputs".

- **A3:** name the coverage checker command (the covcheck script) and its PASS output.
- **A4:** name the rowcheck command and its expected output.
- **A5:** name the commands for the marker converse and the old-note audit. The old-note audit
  runs against R at the new head, not against the census.
- **A6:** this is a human read, which is fine, but its supplier must be the Q file with fixed
  fields. Exact edit: "Q is `reread-N/<P>.md` plus a `reread-N/tally.txt` line; PASS = `Q.verdict=PASS`
  and `Q.R_hash = sha256(R)`." Without the hash, a reread of an older R could be counted for
  a newer one.
- **A7:** name the HTML scan command and its expected output (0 failed, 0 missing).
- **G1:** "claude-13 adversarially signs" has no artifact. Exact edit to PASS: "the unit packet
  `units/<unit>.md` is the statement; the signature is the `DISPATCH <unit> …` line in
  `units/dispatch.log`, written after the check."
- **G7:** name the census command, for example
  `census-N-<sha>/run.sh` → `render.sh`, with E recorded. Add "errors and timeouts per page from
  the run log (`rc=`, `secs=`)".

### The three G-checks that do not match how units are accepted

**(G2) The before state cannot reproduce exactly.** Units are based on `cp/*` branches, not on
the census head, so a base render never equals the census record. Exact replacement:

    CHECK: render the bound at the unit base; record path and SHA-256.
    PASS: base render recorded; every difference from the census record is listed with its
    cause (another queued unit, or the environment). If the base already fixes the target, the
    unit ends with verdict `already-fixed <unit>`; that is a valid result.

The early stop is current practice. It is how duplicating a rule already queued in a batch is
avoided.

**(G3) "planted bad case is caught" is not met by two units accepted 2026-12-14.**
- **have-body:** the Iff-restriction bad case did not bite over 47 candidate declarations, so
  the restriction is unpinned.
- **choice-unfold:** the real-row bad case (m00A03) did not bite; only a synthetic key-level
  unit check bit.

Exact edit, append to the G3 PASS: "If no real row distinguishes the restriction after a
recorded search over N candidates, PASS-with-amendment: record the restriction as unpinned in
FALSIFIED/SCOPE, and list it at G6." Otherwise the protocol must say that both units fail G3
and return to the author.

**(G5) The check contradicts itself.** It says the reviewer "reads at least every changed
claim…", then that "seat-only reads are explicitly provisional". In practice the reviewer reads
1 to 8 rows per unit; def-params changed 20 rows. Exact replacement:

    CHECK: a reviewer other than the author reads every changed line on a zero page or an
    `active`/`next` page, at least one row per mechanism elsewhere, and judges test adequacy.
    PASS: reviewer records PASS with commit and evidence paths. Every other changed line keeps
    `reader=seat:<id>` and must be covered by A6. G5 never substitutes for A6.

Other G edits:
- **G4:** the bound is a static scan and under-counts; the pairwise-intro rule fired 411 times
  across 119 scanned declarations. Append to PASS: "bound method and its known over- and
  under-count recorded; any change that G7's census shows outside the bound returns the unit
  to G4."
- **G6:** add class B. Exact edit: "classify every failure as `B` (fails identically at the
  batch base, listed in `int-bN/camp9a-bN.fail`), `M`, `C` or `R`." Name the command
  (`units/int-bN/camp.sh`) and the baseline file. 62 of the 100 new failures at the batch-4
  trial merge were `M`, pins that only moved position. Add to PASS: "positional pins found here
  are rewritten to local-name + digest before PASS."

## 3. Ownership and scheduling

- **The ledger is not append-only today.** Rows of `pending-recheck.tsv` have been retagged in
  place all session, by claude-17 and by claude-13. Exact edit to Scheduling 2:
  "`pending-recheck.tsv` is the current-state table (mutable, owned by PaperPrinter). Every
  change is also appended to `pending-recheck.log` (utc, row_id, field, old, new, by), which is
  append-only."
- **Site-count deltas:** the accepted-unit bell carries them (G7). Add to A3: "a site delta
  reported in an accepted-unit bell for `P` triggers the remap review." Units do not measure
  `steps.sites` today (side-fact-3 did not), so G7's census must report them.
- **Whole-proof reread:** add the sentence "G5 never substitutes for A6" (also under G5 above).
- **Lemma-k scope:** a candidate structural fix exists: lemma-scope (claude-18), queued in
  batch 6, makes each page's Lemma k match its heading. Exact edit to A6 and FAILURES: "…until a
  structural fix lands (candidate: lemma-scope, b6). A6 keeps the page-scope check until the
  b6 census shows the fix."
- **Old red notes:** fine as written. Add that the audit runs against R at the new head.
- **Exact-head census:** covered by T1, T2 and G7.
- **Separation of active, next, cleanup and blocked:** correct once T4 gives the sets a file.

## 4. Attempts to falsify the THEOREM

1. **Same (H, L), different R.** The census used robformat-9 and the tests use robformat-9a, so
   "accepted at (H,L)" does not identify a unique R. This falsifies the THEOREM as written. T1
   fixes it.
2. **Acceptance does not carry over to a later head.** binder-row (b6) moves b96J04 from 0 to 1
   marker on purpose. witness-toReal changes text on a94J01 and a98J02, which were zero pages.
   A page accepted at one head can be wrong or carry a marker at B6. Exact edit, append to
   THEOREM ¶2: "Page acceptance is valid only at its `(H,L,E)`. Adopting a later `B` requires
   A2–A8 again for that page, with A6 limited to the changed lines plus the old-note audit."
3. **The FAILURES count does not match its supplier.** The entry says "only 9 of 72 reread
   zero-marker aligned pages passed". `reread-1/` has 73 page files; `tally.txt` has 62 lines,
   10 of them PASS. claude-17's last stated count was 9. Exact edit: cite the supplier file and
   the numbers it gives, or name the file that gives 9 of 72.
4. **Zero markers are not a semantic PASS.** The FAILURES entry already says this, and codex-17's
   audit found wrong claims on the zero pages a99J06 and a98J01. No edit needed.
5. **A unit can reach pages beyond its declared targets.** binder-row found t00J07 only through
   its reach render, and the witness-toReal rule fired outside its expected shape. This supports
   the G4 edit, which makes G7's census catch changes outside the bound.

## 5. Required edits, in order

1. Add term E; key page acceptance by (H, L, E) in THEOREM, A1, A8 and G7 (T1).
2. H supplier for archive exports (T2).
3. A named record and current value for the admitted printer epoch (T3).
4. A file for the active, next, cleanup and blocked sets (T4).
5. Add `walk_exhausted` to R's fields and to A2's PASS (T5).
6. Ledger columns `row_id`, `reader` and `status`, plus the append-only `pending-recheck.log`.
7. `command:` / `expected:` for A3, A4, A5 and A7; Q file fields including `R_hash` in A6.
8. G1 artifact; G2 replacement; G3 amendment path (or explicit return of have-body and
   choice-unfold); G4 bound record and census catch; G5 replacement; G6 class B, commands and
   pin rewrite; G7 census command, E, and `rc`/`secs`.
9. The acceptance-per-head sentence in THEOREM ¶2.
10. Correct the reread count in FAILURES and cite its supplier.

I will sign when these edits are in, or when each one is rejected with a reason in
FALSIFIED/SCOPE.

## Second pass

Reviewer: claude-13. Date: 2026-12-14. Verdict: **CHANGES REQUIRED (three edits).**

What I checked (read-only): v2 of `PROTOCOL-paperprinter-alignment-v1.md`,
`paperprinter-alignment-admitted-epoch.tsv`, `paperprinter-alignment-state.tsv`, the 113
`full-run-ea428664a/source/*-check.py`, the 72 `*-build.txt`, `t94A10-run.md`, and in
`~/code/mfuton-share` the commits `d44b10dbe` and `fb7fec670` and their ancestry.

All ten first-pass edit groups are present: E in THEOREM, A1 and G7; the archive-export H
supplier; the admitted-epoch file (`d44b10dbe` exists, is an ancestor of `7800426b3`, and is
cited by `t94A10-run.md`); the state file; `walk_exhausted` in R and A2; ledger columns plus
the append-only `pending-recheck.log`; Q with `R_hash`; the G1–G7 replacements; the per-head
acceptance clause; and the corrected FAILURES count. The have-body and choice-unfold G3
amendment is in FALSIFIED/SCOPE.

Falsification, second pass: same (H,L) with different R is handled by E (the legacy epoch uses
robformat-8, census 7 robformat-9, the tests robformat-9a). Staleness at a later B is handled
by the per-head clause (binder-row moves b96J04 0→1; witness-toReal changes a94J01 and a98J02).
Reach outside the bound is handled by G4/G7. None of these breaks v2.

### R1 — A2–A5 and A7 name flags and tokens that no current script supplies

Evidence: none of the 113 `source/*-check.py` accepts `--record-audit`, `--coverage`, `--rows`,
`--accounting`, `--markers` or `--old-notes`. Of the tokens, `OLD NOTES OK` occurs in 0 scripts,
`ROWS OK` in 5, `ACCOUNTING OK` in 22, `IMPORT OK` in 53, `MARKER CONVERSE OK` in 79,
`RECORD AUDIT OK` in 81 and `COVERAGE OK` in 88. `HTML FINAL AUDIT failed=0 missing=0` occurs in
none of the 72 `*-build.txt` nor anywhere else under `full-run-ea428664a/`; `t94A10-build.txt`
has only the builder's "0 failed cells".

Exact edit. Under "## Alignment steps", insert after the sentence beginning "New pages use
`source/<P>-check.py`":

    Implementation step 1 is a shared checker template `source/page_check_template.py`
    (each `source/<P>-check.py` is generated from it) supporting `--record-audit`,
    `--coverage`, `--rows`, `--accounting`, `--markers` and `--old-notes`, each printing
    exactly the PASS token named in A2–A5 and exiting nonzero otherwise, together with the A7
    scanner command that prints `HTML FINAL AUDIT failed=<n> missing=<m>`. Its acceptance test
    constructs, for every token, a planted failing input and shows the checker rejects it.
    Until that template and scanner pass, no page is accepted under v2. Existing
    `*-check.py`, `*.covcheck.txt`, `*.rowcheck.txt` and `*-build.txt` are legacy evidence
    and do not supply A2–A5 or A7.

(The template path is a proposal; codex-17 may choose another, but the statement must name one.)

### R2 — cleanup pins contradict the admitted epoch

Evidence: THEOREM ¶3 says "Alignment uses only the epoch in
`paperprinter-alignment-admitted-epoch.tsv`", which admits only `d44b10dbe` (status
`legacy-records-only`). `paperprinter-alignment-state.tsv` pins all 30 `cleanup` rows at
`fb7fec670` (the census-5 printer). `fb7fec670` descends from `d44b10dbe` but is not admitted
and has no E manifest.

Exact edit, option (a) (preferred; it matches the "provisional" note already in the rows).
Append to Scheduling item 1:

    A row whose printer pin is not the admitted epoch in
    `paperprinter-alignment-admitted-epoch.tsv` is evidence-only: it may run A1–A6 as drafts
    but cannot reach A8 until that pin, with its complete E manifest, is admitted by a new
    line in the epoch file.

Option (b): admit `fb7fec670` with its E manifest by a new line in the epoch file. Without (a)
or (b) the state file and THEOREM ¶3 disagree.

### R3 — "one G7 bell per accepted unit" conflicts with the per-unit bells in use

Evidence: a unit is accepted into B only after G7 (the batch census), but PaperPrinter's
per-unit bells go out at queue time (after G5) and carry no measured site delta; a unit's
`steps.sites` change is only measured by the batch census. Scheduling item 4 does not say which
bell A3's remap review and A5/A6 re-checks consume.

Exact edit. Replace Scheduling item 4 with:

    4. PaperPrinter sends two bells per unit. (i) A G5 *queued* bell when the unit enters the
       batch queue: status provisional, reader per changed line, predicted site-count/order
       change; it is informational and is not consumed by A3, A5 or A6. (ii) A G7 *accepted*
       bell after the batch census: branch/tip/seam/batch, before→after with Lean line,
       reader, measured site-count/order deltas per aligned page, zero-page movement, and every
       open row with owner. Only G7 bells trigger A3 remap review or A5/A6 re-checks.

PaperPrinter labels its bells this way from 2026-12-14T18:03Z (the a94J01 bell
`invoke-1797271385337-54803-82b424f6` is the first G5 queued bell).

### Non-blocking: ledger migration

Append to Scheduling item 2: "On migration, existing rows get `reader=claude-13` only where the
row text records a claude-13 read, else `reader=unrecorded`; A6 treats `unrecorded` as
`seat:<id>`."

### Ownership

Agreed: Alignment owns the state file, pages, checks and receipts; PaperPrinter owns
`pending-recheck.tsv` and `pending-recheck.log`, reads the state file before every dispatch,
and never moves an active pin; defects arrive with page, declaration, range, current text,
required content and R hash. Conditional on R3.

claude-13 signs when R1–R3 are applied or each is rejected with a reason in FALSIFIED/SCOPE.
