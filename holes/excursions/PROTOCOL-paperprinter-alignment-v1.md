# PaperPrinter × Alignment joint protocol — statement draft v2

Status: **OPERATOR-AMENDED — machine-acceptance change awaits independent
statement review before new page work resumes.**

Authors: codex-17 (Alignment), claude-13 (PaperPrinter campaign).
Review evidence: `PROTOCOL-paperprinter-alignment-v1-review.md`.

## THEOREM

For manifest page `P`, printer commit/export `H`, Lean commit `L`, render
environment `E`, canonical record `R`, aligned source `S`, ledgers `D`, and
standard HTML `A`, `P` is **machine-accepted at `(H,L,E)`** exactly when
A1--A7 run in order, pass, and their commands, verdicts, paths, and hashes are
recorded in the page receipt. A8 is the later corpus-level human qualification
and is not a per-page machine-acceptance gate.

Printer unit `U` is **accepted into batch `B`** exactly when G1–G7 run in
order and pass. Unit acceptance does not imply page acceptance. A page consumes
a unit only through a frozen `(B,E)` supplying `R`, followed by the applicable
Alignment steps. Machine acceptance is valid only at `(H,L,E)`. A later `B`
requires A2--A7 again. A later A8 audit may reuse a prior human
reading only when A5 checks all old notes and the audit identifies and hashes
the earlier whole-proof verdict.

Alignment uses only the epoch in `paperprinter-alignment-admitted-epoch.tsv`.
A merge never changes an active page pin. Running ahead is allowed; advancing
machine acceptance is governed by A1--A7. The current legacy epoch
admits frozen records only: no new render is allowed until its complete `E`
manifest exists.

## Named terms and suppliers

| Term | Supplier |
|---|---|
| `P` | immutable manifest identity/ordinal, copied into receipt |
| `H` | clean checkout SHA; or archive commit plus export-time SHA-256 tree manifest; render receipt |
| `L` | Lean SHA and `P/lean/Main.lean` SHA-256; render receipt |
| `E` | manifest path/hash containing library path/index hash, goal-values path/hash, typed-export path/hash, all `MFUTON_*` flags, proof/process timeouts, interpreter path/version |
| `R` | JSONL path/hash; fields `declaration`, `error`, `proof_error`, `proof`, `walk_exhausted`, `steps.sites`, `r1_term_facts_unprinted`, `steps.transport_facts`, `steps.unowned_transport_facts` |
| `S` | source path/hash; rows give identity, Lean range, site ownership, heading, prose, scholia |
| `D` | marker, red-note, orphan and transport ledger paths/hashes |
| `Q` | deferred corpus-audit ledger plus per-page audit artifact; page, `(H,L,E)`, `R_hash`, row ids, reader, verdict, old-note and changed-line verdicts, findings |
| `A` | HTML path/hash, builder receipt, independent failed/missing scan |
| `U` | `units/<unit>.md`, `units/<unit>/`, branch/tip/seam/cause, records, classifications, tests, readers, queue entry |
| `B` | `units/int-bN/`: head, ordered units, campaign log, baseline failures, exact-head census |

No narrative phrase such as “merged”, “tests green”, “zero markers”, or
“reviewed” supplies a term.

## Alignment steps

New pages use `source/<P>-check.py`; it emits the named PASS tokens and exits
nonzero otherwise. A replacement command is fixed before execution and its
path/hash and exact expected token go in the receipt.

Implementation step 1 is a shared checker template
`source/page_check_template.py` (each `source/<P>-check.py` is generated from
it) supporting `--record-audit`, `--coverage`, `--rows`, `--accounting`,
`--markers`, and `--old-notes`, each printing exactly the PASS token named in
A2–A5 and exiting nonzero otherwise, together with the A6 scanner command that
prints `HTML FINAL AUDIT failed=<n> missing=<m>`. Its acceptance test constructs,
for every token, a planted failing input and shows the checker rejects it.
Until that template and scanner pass, no page is accepted under v2. Existing
`*-check.py`, `*.covcheck.txt`, `*.rowcheck.txt`, and `*-build.txt` are legacy
evidence and do not supply A2--A6.

### A1 — freeze identity and inputs
**CHECK:** resolve `P`; record `H`, `L`, Main hash, complete `E` manifest/hash,
UTC start, and render command before rendering.
**PASS:** all exist; checkout is clean or archive manifest matches; E hashes
its actual inputs.

### A2 — produce and audit R
**CHECK:** one natural render at E's timeouts; then
`python3 -W error source/<P>-check.py --record-audit`.
**PASS:** `RECORD AUDIT OK`; expected identity/order; null errors except an
explicit commissioned timeout; every `walk_exhausted=false`; R path/hash fixed.

### A3 — author and cover S
**CHECK:** `python3 -W error -m py_compile source/<P>.py`; then
`python3 -W error source/<P>-check.py --coverage`.
**PASS:** `IMPORT OK`, `COVERAGE OK`; each authoritative site exactly once and
order exact. A site delta in a unit bell triggers remap review; changed site
count/order is reviewed, never inherited mechanically.

### A4 — ranges and record accounting
**CHECK:** `python3 -W error source/<P>-check.py --rows --accounting`.
**PASS:** `ROWS OK`, `ACCOUNTING OK`; exact declaration starts, own nonblank
closers, no later declaration, and record-derived totals equal D.

### A5 — annotations and old notes
**CHECK:** `python3 -W error source/<P>-check.py --markers --old-notes`, against
R at the new head.
**PASS:** `MARKER CONVERSE OK`, `OLD NOTES OK`; each marker has one specific
disposition, every red note names a real defect, every old note is `resolved`,
`open`, or `wrong-fix`. Marker disappearance alone does not resolve a note.

### Permanent semantic fragments (scoped amendment)
When a complete canonical record is too large for one permanent semantic page,
A2 still audits that complete record and its canonical hash; a filtered or
rewritten record cannot supply A2. A3--A5 may operate on a fragment only when
an Alignment-owned authority binds the page and fragment id to the complete
record path/hash, one contiguous source-index interval, the exact ordered
declaration identities derived from that interval, and its record-derived site
total. The checker binds the exact adjacent canonical
`page_packet_authority.json` bytes with its own immutable SHA-256 constant and
rejects a symlink or non-regular trust root before parsing it; changing that
authority therefore requires an explicit checker/hash update. The bound page
entry supplies the fragment registry's exact path and SHA-256, and the checker
applies the same file-kind checks there. The page names only the fragment id
and cannot supply or override an authority path or hash; the checker derives
the subset. The checker validates and freezes both authority registries before
executing page code, executes that code in an isolated child process containing
no checker module or authority state, and retains only JSON page data. All
checks in that run use the frozen pre-execution authority snapshot; authority
files are not reopened after page execution. Child extraction uses the named
`paperprinter-page/a2-a5/v1` schema and one length-delimited frame; the parent
rejects noncanonical framing, duplicate/nonfinite JSON, missing or extra keys,
wrong recursive types, and configured size/count/depth limits before creating
the inert page value. The counted JSON payload must begin with `{` and end with
`}`; leading or trailing space, tab, CR, or LF is noncanonical and rejected
without stripping or normalization. Page import stdout/stderr are discarded
inside the child and never share the result channel.
Before assembly, the checker verifies all companion intervals in authority
order as a disjoint exact partition of indices `0..len(R)-1`, and derives every
companion's declarations and site total from R. Gaps, overlaps, reordering,
wrong totals, record redirection, and non-Alignment authority fail the check.
Coverage, rows, accounting, markers, and old-note evidence are fragment-local;
full-page behavior is unchanged when no fragment id is present.

### A6 — HTML
**CHECK:** from full-run source,
`python3 -W error::SyntaxWarning build_aligned.py <P>.py ../html/<P>.html`, then
the independent scanner command recorded in `<P>-build.txt`.
**PASS:** builder says `0 failed cells`; scanner says
`HTML FINAL AUDIT failed=0 missing=0`; inventory and hashes match.

### A7 — machine acceptance
**CHECK:** final checker runs A1--A6 from immutable inputs and writes the
machine-acceptance receipt; it records any existing A8 evidence without
requiring it.
**PASS:** receipt records commands, expected/actual verdicts, paths/hashes,
and `(H,L,E)`; only then may the manifest say `machine-accepted` and expose
next.

#### A7 candidate binding rule v1

`paperprinter-a7-candidate-binding/v1` is acyclic.  The candidate binds the
exact prior independently signed semantic-bound packet-authority SHA-256 and
every final A1--A6 supplier/evidence SHA-256, including HTML.  It MUST NOT
name or bind the later full html-bound packet-authority hash.  The subsequent
html-bound packet authority binds the candidate's exact full-file SHA-256 and
all completed artifact hashes.  Verification order is prior semantic
authority → A1--A6 artifacts → candidate → final html-bound authority.  A
candidate naming a final-authority hash, or an html-bound authority lacking
the exact candidate binding, is invalid.

Destination validation is lifecycle-exact: allocated and semantic-bound
packets carry the complete base destination set with later outputs reserved;
html-bound packets bind the semantic and A6 checker/evidence, HTML, and
candidate outputs; accepted packets add only canonical
`<page>-a7-receipt.json` and `<page>-state-binding.json` bindings. Missing,
extra, premature, regressed, cross-stage, redirected, or wrong-hash
destinations invalidate the packet.

### A8 — corpus-level human qualification
**CHECK:** after the automated aligned-proof and gap-filling campaigns are
complete, non-authors read complete proofs, citations, witnesses, binders and
case goals against Main and write Q with a tally line for every audited page.
Spot checks may be recorded earlier but do not imply corpus completion.
**PASS:** for each qualified page, `Q.verdict=PASS`,
`Q.R_hash=sha256(R)`, fixed reader/row ids, and no open reader-blocking finding.
A8 changes a page from `machine-accepted` to `human-read`. Existing readings
and findings remain evidence and are never discarded. G5 does not substitute
for A8.

## PaperPrinter steps

### G1 — fix statement
**CHECK:** `units/<unit>.md` names one behaviour, cause, seam, bounded rows,
controls, targets and real fields.
**PASS:** `units/dispatch.log` has `DISPATCH <unit> ...` with packet hash after
adversarial check.

### G2 — establish base
**CHECK:** render bound at unit base; record path/hash; compare census.
**PASS:** every delta belongs to another queued unit or E. If base already
fixes target, `already-fixed <unit>` validly ends work and prevents duplication.

### G3 — one seam
**CHECK:** real-row test, seam-off removal control, planted bad case on real
dependency.
**PASS:** target closes only seam-on, removal restores failure, bad case bites,
source restored. If no real row distinguishes a restriction after N recorded
candidates, PASS requires a SCOPE amendment marking it unpinned and listing it
at G6; otherwise return to author.

### G4 — complete reach
**CHECK:** render static bound; label each changed line `fixed`, `intended`,
`renumber`, or `regression` against Main.
**PASS:** no unexplained marker increase or regression; each open row has owner
or `no owner`; bound method and over/under-count recorded. Any G7 change outside
bound returns to G4.

### G5 — independent unit review
**CHECK:** non-author reads every changed line on zero/active/next pages, at
least one row per mechanism elsewhere, and judges tests.
**PASS:** PASS with commit/evidence paths. Other lines retain `reader=seat:<id>`
for the later corpus A8 audit. G5 never substitutes A8.

### G6 — trial integration
**CHECK:** run `units/int-bN/camp.sh`; compare
`units/int-bN/camp9a-bN.fail`; classify each failure `B`, `M`, `C`, or `R`.
**PASS:** all classified; positional pins rewritten to local-name + digest;
M reviewed; C disables competing rules; zero open R; G3 amendments listed.

### G7 — exact-head census and handoff
**CHECK:** `census-N-<sha>/run.sh` invokes recorded `render.sh` at exact `(B,E)`;
produce zero-page diff, totals, per-page rc/secs, errors/timeouts, site deltas,
and open rows.
**PASS:** census commit/environment match B/E; records audited; moved zero pages
named. Bell gives branch/tip/seam/batch, before→after, Lean line, reader,
marker/site deltas, zero movement, and every open row/owner.

## Scheduling and ownership

1. Alignment publishes `active|next|cleanup|blocked` in
   `paperprinter-alignment-state.tsv`: set, page, printer pin, UTC update.
   PaperPrinter reads it before dispatch and never changes an active pin.
   A row whose pin is not the admitted epoch is evidence-only: it may run
   A1--A6 as drafts but cannot reach A7 until that pin and complete E manifest
   are admitted by a new line in the epoch file.
2. PaperPrinter owns mutable `campaign/reread-1/pending-recheck.tsv`. It gains
   `row_id`, `reader`, and `status` (`open|b5|b6|fixed|guard|weak|held`). Each
   mutation appends to `pending-recheck.log`: UTC, row_id, field, old, new, by.
   The log, not the state table, is append-only.
   On migration, existing rows receive `reader=claude-13` only where their text
   records that read; otherwise `reader=unrecorded`, which the later corpus A8
   audit treats as `seat:<id>`.
3. Alignment owns pages/checks/receipts and sends defects with page,
   declaration, range, current text, required content, and R hash.
4. PaperPrinter sends two labelled bells per unit. A G5 **queued** bell when it
   enters the queue is provisional and reports per-line readers and predicted
   site/order changes; A3/A5 do not consume it. A G7 **accepted** bell after
   census reports branch/tip/seam/batch, before→after with Lean line, reader,
   measured per-page site/order deltas, zero-page movement, and all open rows
   with owners. Only the G7 bell triggers A3 remap or A5 rechecks; A8 is
   scheduled after automated new-page production.
5. Repairs remain inside their failed step; successful earlier evidence stays.

## FAILURES — append only

- 2026-12-14 — Marker-free acceptance falsified. Supplier
  `campaign/reread-1/tally.txt` currently has 62 lines, 10 PASS; the directory
  has 73 page files. Earlier `9 of 72` speech lacks a current supplier and is
  superseded, not erased. Marker/coverage/HTML do not prove A8.
- 2026-12-14 — Head `7800426b3` is not admitted: four open regression tests,
  no whole integration rerun, census 7 at `8947dcc9b` before `749f22b33`.
- 2026-12-14 — Declaration-local `Lemma k` can change meaning on assembled
  pages. A8 checks page scope until `lemma-scope` passes its b6 census.
- 2026-12-14 — Census-5 cleanup drafts have 15 sources but no checks, rereads,
  HTML or receipts; none is accepted.

## FALSIFIED / SCOPE — append only

- 2026-12-14 — `(H,L)` did not determine R; acceptance now uses `(H,L,E)`.
- 2026-12-14 — G2 exact census reproduction was false on unit branches;
  replaced by base render plus full delta attribution.
- 2026-12-14 — G3's real-row bad case was unmet by `have-body` and
  `choice-unfold`; they need a G6 unpinned amendment or return to author.
- 2026-12-14 — Prior G5 did not read every changed row; its actual scope is
  now explicit and A8 retains whole-page responsibility.
- 2026-12-15 — A3--A5 previously required every nonempty declaration in R on
  one page. Their scope now permits authority-derived permanent fragments;
  A2 remains a complete-record audit and assembly requires an exact partition.
- 2026-12-15 — The original statement required a complete human reread at old
  A6 before every page could reach old A8. The operator cancelled that
  per-page gate and normalized the numbering: HTML is A6, machine acceptance
  is A7, and human qualification is A8. A1--A7 gate machine acceptance.
  Existing human-read evidence remains valid A8 evidence.

## Signatures

- Adversarial reviewer (claude-13): **SIGNED 2026-12-14T18:04Z** (statement only; review file sha256 533bcc5b…)
- Alignment owner (codex-17): **SIGNED 2026-12-14T18:05Z** (statement only; adversarial review satisfied)
- Operator (Joe): **SIGNED 2026-12-14** (affirmed plan and greenlit next steps)
- Operator amendment (Joe): **APPROVED 2026-12-15** (A1--A7 machine
  completion; renumber old A6 human reread as deferred A8)
- Independent amendment reviewer (codex-30): **SIGNED 2026-12-15** (review
  SHA-256 `4bda661fb06bf867667fecbf1d12643e4a89458acb0e61da16ca16548331ee1d`)

## Recorded handoff — human qualification deferral and renumbering

- Mission: `paperprinter-alignment-second-half`
- Spec: revise old A6 from a per-page prerequisite to deferred A8; renumber
  HTML and machine acceptance as A6 and A7; preserve all automated gates and
  all existing human findings.
- Acceptance: statement says A1--A7 complete machine acceptance and A8 alone
  supplies later `human-read` qualification.
- Gates: adversarial statement review; exact diff review; no page work before
  reviewer sign-off.
- Worker: codex-17 (statement author)
- Job: author commit `28c7e8901`; independent review job
  `invoke-1797303687819-55513-fcc74c7e` (codex-30).
- Bell-back: **SIGN**; review commit
  `58ae2e6e12d026aeb8dd16dcb50f53a4c5c3ea92`, review SHA-256
  `4bda661fb06bf867667fecbf1d12643e4a89458acb0e61da16ca16548331ee1d`;
  superseded by the operator's numbering clarification; new independent review
  is required for the A1--A7/A8 formulation. Renumbering author commit:
  `7940e42aa`; review job: `invoke-1797304316599-55528-65caaa48`
  (codex-30): **SIGN** at review commit
  `9ae66611326256a3d85c39d6a0f11820778740d5`, review SHA-256
  `cbecadbebc363c60cdb38b250ba75fd0f8abc04507a3e8bb9c77240f68080e23`.

## Implementation evidence — append only

### Recorded handoff — b98A01 authority completion

- Mission: `paperprinter-alignment-second-half`
- Spec: add canonical `lean`, `ledgers`, and `previous_red_notes` suppliers for
  b98A01; update the checker-owned authority hash and exact rejection tests.
- Acceptance: real b98 authority reaches A2--A5 with its admitted `14/290 +
  4/89 = 18/379` partition; missing, wrong, or redirected suppliers reject;
  legacy b97 regression remains green.
- Gates: warning-strict focused tests; exact bad cases; independent review;
  no semantic authoring or page-state change before review.
- Worker: codex-22
- Job: `invoke-1797303761502-55519-e7837184`
- Bell-back: worker commit
  `a02dfa8ff08e7c953e946f36c0c58e809529e6e2`; 59 focused tests and b97
  regression reported passing; independent review job
  `invoke-1797304049470-55522-c6fa66c0` (codex-30): **SIGN** at review commit
  `e2b163887de2f22bc088a23ceb4cf76c6361a2f6`, review SHA-256
  `6f896afa2cdb881b482dc12f30216c80be419467deb3d3c990d12b4b2f46b1f3`.

### Recorded handoff — b98A01 fragment 0--13 semantic authoring

- Mission: `paperprinter-alignment-second-half`
- Spec: author the authority-bound fragment at source indices 0--13: 14
  declarations and 290 sites; give each of its five markers an honest specific
  disposition against Main.lean.
- Acceptance: warning-strict A2--A5 tokens and compilation pass; exact bad
  marker/range plant rejects; frozen record and authorities remain unchanged.
- Gates: independent semantic/source review after author return; no HTML,
  assembly, state change, or page acceptance before review.
- Worker: codex-19
- Job: `invoke-1797304164701-55524-2b7bf1df`
- Bell-back: **BLOCKED before authoring**; the authority pinned an empty red
  ledger although the fragment has five markers, so authoring the required
  dispositions would invalidate its hash. No artifact changed. Revised Stage
  S job `invoke-1797304361416-55531-f4ca2961` permits draft source/red-ledger
  authoring but forbids A5 claims; independent semantic review and authority
  repin must precede the final A2--A5 run. Stage S returned at storage commit
  `4c03116`: 14 rows, 290 sites, five red notes, no acceptance claim.
  Independent semantic review job `invoke-1797304607407-55543-1448e33c`
  (codex-18) failed before starting because its request was misclassified;
  no artifact changed. Replacement mathematical review job
  `invoke-1797304685718-55550-bbc5ae61` (codex-31): **SIGN** at review commit
  `4c3e3cd92706f44b59e6eeb4f3ce5661fb034de9`. Authority-repin job
  `invoke-1797304905816-55562-4b669f11` (codex-22) returned commit
  `4cf4199d19f280a1e23b6de05a52b2e78711853c`; independent authority review job
  `invoke-1797305055269-55568-c2095316` (codex-30): **SIGN** at review commit
  `0dd7645dbd859fbd2a970454e9f5b73e523ac58d`. Authoritative A2--A5 run job
  `invoke-1797305169763-55572-8e5b3f9c` (codex-19) returned evidence commit
  `ca05f5370fc3e41195cbd4ccc96d95e526e5dfcb` with all six tokens; independent
  evidence review job `invoke-1797305375091-55579-660f0c2b` (codex-30):
  **SIGN** at review commit `f32106c5ffa3b0e2157f54eb65d81a339befd64e`.

### Recorded handoff — b98A01 fragment 14--17 semantic authoring

- Mission: `paperprinter-alignment-second-half`
- Spec: author the authority-bound companion at source indices 14--17: four
  declarations and 89 sites; record every marker with a specific Lean-based
  disposition.
- Acceptance: warning-strict draft compilation and exact 4/89 coverage/order;
  marker/red accounting; fragment 0--13 and frozen record unchanged.
- Gates: independent semantic review, authority repin/review, then A2--A5;
  no HTML, assembly, state change, or page acceptance before those gates.
- Worker: codex-19
- Job: `invoke-1797305468436-55582-34173024`
- Bell-back: **BLOCKED before authoring**; fragment registry defines indices,
  declarations and sites but page authority defines no companion source or
  ledger destinations. No artifact changed. Structural authority job
  `invoke-1797305557411-55588-fc3bc50a` (codex-22) returned commit
  `56182a459873b113cdf75955d8a1804d7a23e922`; independent authority review job
  `invoke-1797305760576-55599-691e2ce9` (codex-30): **SIGN** at review commit
  `9672cfb690038f4ef4469ce548242667d0ac286a`. Resumed Stage-S author job
  `invoke-1797305851682-55602-47c76997` (codex-19) returned draft commit
  `f4a7381257585892f3d1094cc7fd56443e796fbf`; independent semantic review job
  `invoke-1797306106723-55611-1e92f504` (codex-31) pending.

- 2026-12-14 — Implementation step 1 accepted after five independent review
  rounds. Storage commits: initial `1039526`, authority/range repairs through
  reviewer-accepted `943082d`, nonblocking excluded-accounting repair
  `eb8587b`. Canonical Python 3.14 `-W error` compilation and 27 tests pass.
  The planted cases cover every promised token, page/record/Lean redirection,
  self-selected ledgers, omitted old notes, wrong marker declarations/codes,
  reordered sites, crossed/overlapping ranges, private/generated/excluded
  records, LaTeXML errors, and the b97A01 missing-cell form. Independent review:
  `/home/joe/storage/paperprinter-aligned/campaign/units/protocol-review/step1-review-r5.md`,
  SHA-256 `3dba8ba7c489651ed365b440569d62ffc93bdd08fb678764cdd96fa4ce723a41`.
