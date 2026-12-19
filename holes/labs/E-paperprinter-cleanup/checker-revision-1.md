# Checker revision 1 (the only one), 2026-12-19

The room checker is `~/notes/claude-34/pilot-20/roomlib.py` (sha256 5e37a3b8..., no repository; copies in
`~/storage/paperprinter-aligned/g4-*/roomlib.py`). Per D8 it is revised once, here, then frozen.
Every defect below was found by a ppq worker; the item directory holds the evidence.

| id | defect | evidence (ppq item) | rule |
|---|---|---|---|
| C1 | interior lemmas of a named procedure (default simp-set lemmas, `_simp_N`, instances, side-condition proofs) counted as unprinted; `ring` side goals | gc3385ce7 (proto/d2.patch), g5db9b90b, g8f3cebf6, gc3ec381f, g37a5112c | D1, D2, D3 |
| C2 | `certificate()` returns not-named when no walk step owns the proof, before its `final_proc_eids` match (whole proof is one simp printed "by simplification") | g88b3db80 (patch proposed in the item dir) | D2 |
| C3 | calc rows are not Steps, so a calc row's procedure certificate is charged to the enclosing let/claim sentence | g79b4e053, ga8c10813 (23 rows naming ring/field simplification) | D2 |
| C4 | gap marks read from the walk's final sentence, not the printed text: a closer hidden inside a D1.3 "calculation not displayed" let carries the walk's R2.1.1 mark | gb65f1679, g266a31d0 (a02J03 closer 4775) | attribute to the printed D1.3 step |
| C5 | owner-kind mismatch (closer vs have) misses a printed sentence | g067cf789 (a97A08 count_inner) | |
| C6 | reading-text match counts a text shared by many lemmas ("algebra", 107 lemmas) as naming one | g7e128adf | a shared text names nothing |
| C7 | regularity combinator chains | g9d112fd1 child g7a132702 | D7 |
| C8 | `H_INSTANCE_STATUS_UNRECORDED`: the 23-page harness passes no Lean instance answers (78,247 rows, 95% of that sample) | int1/base1 comparison | harness supplies them, or the row is not counted where no answer was asked |

Acceptance: one patched roomlib; each rule has a selftest with its bad case; the 23 base pages
(`g4-data-fields.ilFr26/pass`, retained walks) are re-scored before and after with no rendering, and the
per-outcome deltas are listed; no hole that a rule does not target changes. Then sha256 is pinned in
ppq (`room_sha`) and D8 applies.

## FROZEN (2026-12-19, reviewed by claude-44)

Revision 1 is `~/storage/paperprinter-queue/room/roomlib-r1.py`, sha256
`3bd63f19c91405341c57aa13107a0979a233fd661f49ddc3357c904ae9f57fee` (report: `REVISION-1.md` beside it; original
`5e37a3b8…` untouched). 45 selftests pass (re-run at review); each of the 7 new ones fails with its rule off.
On the 23 base pages: C1 12 rows, C2 31, C3 14, C4 0 (evidence page not in the sample), C5 0 (producer half
left), C6 8 (narrow rule), C7 28; no untargeted delta.

Rulings at freeze, so nothing is reopened mid-run:
- **C6 stays narrow**: a shared reading text names a head only when no other head sharing it occurs in the
  declaration. The literal "names nothing" rule would re-rule four pinned selftests and turn 54 printed rows
  into holes; not adopted.
- **C8**: the batch render must run `instance_answers.sh` (Lean `isInstance` per page, ~3 s a page) after the
  dump, so `H_INSTANCE_STATUS_UNRECORDED` is not counted where Lean was never asked. With answers, the
  23-page sample goes from 105,009 rows to 26,778.
- Not covered and not to be added during the run: non-`_simp_N` default simp-set lemmas, instances and
  side-condition proofs (need metadata the dump lacks), D3 ring side goals, procedure subsumption for calc
  rows. Places of those kinds go to the dispute list.
