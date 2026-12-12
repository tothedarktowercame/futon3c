# E-paperprinter-full-run — produce aligned proofs and improve printing in batches

**Status:** ACTIVE — Joe approved the 468-page pilot-associated run contract on 2026-12-12;
aligned-page batching and full-set checker promotion are starting.

**Predecessor:** [E-paperprinter-recovery](E-paperprinter-recovery.md), closed after Joe accepted the [ten-page pilot](https://zone.hyperreal.enterprises/wip/paperprinter-aligned/pilot10/). The published pilot was built from mfuton-share `ea428664a51eae7b34f16eca77a5751e59d5bdb6` (`pilot/p3-good`) with robformat-8; see futon3c `7fbef92aa` for the publication record. This is pilot evidence, not a corpus or prospective holdout result.

## Before starting

Record the intended full-run page/module manifest, the exact printer and Lean source revisions, the typed proof export and library/goal-value inputs, and the output/staging location. The pilot pins are examples, not a decision about the full-run inputs. Specify how the checker will use and verify the same manifest and input pins: its current `pilot_pages.json` names ten pages, and its cached base index is looked up by SHA. Do not mistake an old ten-page index for coverage of the full set. No full manifest, tool changes, corpus render, or job dispatch is authorized by this handoff alone.

### Full-run contract (approved by Joe, 2026-12-12)

- **Pages:** the 468 problem ids in
  `~/storage/paperprinter-corpus/all-shuffled.txt`, SHA-256
  `3cdf9e194dbbe50b97420377740fdd22f5c1b727e398e6a0392b344c046325a5`.
  This is the established PaperPrinter competition corpus. It does not silently expand to every
  directory under `apm-lean/problems`: twelve other top-level problems have no typed export and
  several contain admitted library boundaries; `m98J02/out-of-competition` is also excluded.
- **Printer:** mfuton-share
  `ea428664a51eae7b34f16eca77a5751e59d5bdb6` (`pilot/p3-good`), the accepted pilot tip.
- **Lean source:** apm-lean
  `6f4499099df34e8c52830ea30d01f2c17cf58110`, read from the committed tree. Untracked scratch
  files in the historical worktree are not inputs.
- **Typed proof export:**
  `~/worktrees/mfuton-share/codex4-r4/data/tmp/apm-proofs-typed`, produced from mfuton-share
  `e3e0a6780505010cf666f5e739d36ad214c3797b`; its `surface_emit_receipt.tsv` SHA-256 is
  `39fe18f7a59cfc9851301fb0bd529e1b74631b36fd0db4323214ab8bf9455a8c`.
- **Library:** `~/storage/apm-endgame/library/apm-library-decls-robformat-8`, whose recorded
  manifest hash is `1a72f31b4fa3f645a25213a5344d98f6cc726f3f487833f8ca39e88a916b34b5`.
- **Goal values:** `~/storage/apm-endgame/library/apm-library-goal-values-1`, with `index.tsv`
  SHA-256 `a11115713aa63ede1784cc1e5866b1619d531bae2b83a92ee5f5af1e23e41319`.
- **Output and staging:** `~/storage/paperprinter-aligned/full-run-ea428664a/`. Initial records,
  HTML, row maps, check output and source snapshots are immutable before versions for later fixes.
- **Proof render timeout:** 300 seconds per declaration, matching `PROOF_TIMEOUT = "300"` in the
  accepted pilot checker. A 300-second timeout is a printer-performance failure to investigate,
  not permission to increase the limit; the earlier page-author command's 60 seconds was not the
  checker contract.

The promoted checker must accept this manifest and these pins as explicit inputs, persist them in
the base index, and reject a cached index when any pin or the manifest hash differs. Its index is
not keyed by printer SHA alone. `check` and `batch` must return nonzero when any selected render
fails; the pilot's report-only `<render>` behaviour is not an acceptable full-run gate.

## 1. Produce one aligned reference page per job

Use `~/storage/paperprinter-aligned/pilot10/source/PAGE-PACKET.md`, the packet actually used for the pilot. Replace its historical `b15bbe463` / robformat-7 paths with the selected inputs. Worked row maps are `EXAMPLE-b94J02.py` (one declaration) and `EXAMPLE-a94A01.py` (several declarations selected by `decl`) in the same directory. The latest pilot examples, checks, and source snapshots are under `~/storage/paperprinter-aligned/pilot10/staging-ea428664a/`. The shared method is recorded in `futon3/library/math-informalisation/lean-route-is-the-page-route.flexiarg`.

1. Give the author the pinned `Main.lean`, problem statement, harvested informal solution, and printer JSONL with sentence sites (`MFUTON_SENTENCE_SITES=1` with `statement_dump`). Keep the exact printer source snapshots referenced by the site's line numbers.
2. Write a row map with the Lean line range, the matching printer step indices, and an informal explanation following **Lean's** proof. Account for every step of every declaration once, including silent steps. The harvested solution is a comparison, not the reference for what the printer should say. For each step, decide whether it carries an idea or only normalises the current statement. The informal column must state every idea step in reader-facing notation, even when Lean performs it inside `simp` or `rw`; it must collapse a normalisation step to the one fact the reader needs and never reproduce a simp set. Every part and closer must end on its stated goal. Review omission (C4) and over-printing (C5) together: reducing either by increasing the other is not progress.
3. Write red `defect` scholia only for misleading or missing content in the pinned printed proof; quote the passage or locate the omission and say what Lean actually does. Use `blackbox` (blue) for cited lemma content, `divergence` (amber) for a different harvested route, and `encoding` (violet) for differences between the problem and the formal statement. Deliver a separate red-note list with Lean line, printed words or omission, and the C1–C8 category from `~/storage/paperprinter-aligned/red-note-catalogue.md`.
4. On the staged page, run `covcheck.py` and require `COVERAGE OK`; read `rowcheck.py`'s listing against `Main.lean`, including the red-note line references; run `build_aligned.py PAGE.py PAGE.html` from a writable staging cwd and require **zero failed cells**. Coverage alone missed rows placed beside the wrong Lean lines in the pilot. Deliver row map, notes, HTML, check outputs, and start/finish times. Keep the initial HTML and records as the before version when a fix is accepted.

The historical packet, checks, and examples are in `~/storage/paperprinter-aligned/pilot10/source/`. See [the pilot job log](E-paperprinter-recovery.md#ten-page-pilot-aligned-pages-p5-cost-from-2026-12-10) for why the row-alignment listing became mandatory.

Pages too large for one author turn may be split into declaration batches of roughly 200--300
printer steps. A batch is an explicitly marked WIP fragment, covers every step of its named
declarations exactly once, and runs its own control/range/red-note checks. It is not a page, does
not run or claim full-page coverage, and cannot be accepted or used as a printer oracle until all
fragments are assembled, sorted by Lean source order, reviewed across their boundaries, and pass
the ordinary full-page gates. This policy was first needed by m02J05 (69 reader-visible
declarations, 1,308 steps, 1,723 Lean lines).

### Full-run aligned-page log

- **a00J06 accepted (codex-19, 2026-12-12).** Pinned render: 22 declarations and 498 steps.
  The first delivery's 22 declaration-wide rows passed coverage but could not establish local
  sentence provenance, so it was rejected. The accepted page has 80 explicit mathematical rows,
  21 red scholia matching 21 ledger entries, and two encoding scholia. Independent rerun:
  `COVERAGE OK`, zero failed HTML cells, no control characters, no nonmonotone ranges, and no
  Python syntax warnings. This review added full-run packet requirements: TeX-bearing Python
  prose uses raw literals; page/ledger red counts agree one-to-one; C8 statement observations are
  encoding rather than red printer defects; generated or generic row prose is not alignment.
- **a01J06 accepted (codex-18, 2026-12-12).** The declaration-wide first draft and a later
  heuristic/generic 126-row split were rejected. The accepted page has 55 explicit reviewed rows
  covering 20 declarations and 442 steps, with 15 red scholia matching 15 ledger entries.
  Independent rerun: warning-free import, no control characters, no nonmonotone ranges,
  `COVERAGE OK`, and zero failed HTML cells. Codex-17 made the final small artifact fix: read the
  records through `Path.read_text` so strict warning mode does not report an unclosed file.
- **t00J03 accepted (codex-19, 2026-12-12).** 21 explicit rows cover 12 declarations and 130
  steps; six red scholia match six ledger entries, with two encoding, one blackbox and one
  divergence scholion. The longest proof is split into its three argument cases, and its red notes
  distinguish the angle witnesses from the projective scaling witnesses that the printer calls by
  the same name. Independent rerun: warning-free import, no control characters, no nonmonotone
  ranges, `COVERAGE OK`, and zero failed HTML cells.
- **t92J03 accepted (codex-18, 2026-12-12).** Two explicit rows cover the theorem's five steps;
  there are no red defects and one blackbox scholion for the cited Baire-category result.
  Independent rerun: warning-free import, no control characters, `COVERAGE OK`, and zero failed
  HTML cells. Codex-17 corrected a hidden tab in the blackbox's `\texttt` and restored
  `\mathbb{N}`; full-run prose checks must reject tabs as well as other control characters.
- **m02A02 accepted (codex-19, 2026-12-12).** 66 explicit semantic rows cover 56 declarations
  and 557 steps; 20 red scholia match 20 ledger entries, with one encoding scholion. The longer
  finite-support, Fourier-probe, weak-to-strong and final theorem proofs are split at their actual
  mathematical transitions. Independent rerun: warning-free import, no control characters, no
  nonmonotone ranges, `COVERAGE OK`, and zero failed HTML cells.
- **t93A03 accepted (codex-18, 2026-12-12).** The first 60-second author render preserved a
  timeout; restoring the accepted 300-second checker policy rendered all declarations, with
  `quotientHomeomorph` taking 204.758 seconds. 50 explicit rows cover 12 declarations and 173
  steps; 16 red scholia match 16 ledger entries. The quotient-homeomorphism proof is split through
  summand identification, quotient descent, inverse laws and continuity; the final fundamental
  group proof retains the van Kampen/free-product argument. Independent rerun: warning-free
  import, no controls, monotone ranges, `COVERAGE OK`, and zero failed HTML cells.
- **a95A04 accepted (codex-19, 2026-12-12).** 28 explicit semantic rows cover five declarations
  and 195 steps; ten red scholia match ten ledger entries, with two contextual scholia. The long
  proofs preserve midpoint geometry, the even/odd dyadic induction and the limiting primitive
  argument while collapsing routine interval normalization. Independent rerun: warning-free
  import, no controls, monotone ranges, `COVERAGE OK`, and zero failed HTML cells. The run log
  preserves a failed build invoked from a read-only cwd; the unchanged source rebuilt from the
  required writable staging directory.
- **t97A07 accepted (codex-19, 2026-12-12).** 15 explicit semantic rows cover seven declarations
  and 129 steps; three red scholia match three ledger entries, with five contextual scholia. The
  frontier proof retains its connectedness/interior split, and the critical-value proof retains
  both frontier inclusion and exclusion of regular boundary preimages. Independent rerun:
  warning-free import, no controls, monotone ranges, `COVERAGE OK`, and zero failed HTML cells.
- **a94J01 accepted (codex-19, 2026-12-12).** 13 explicit semantic rows cover four declarations
  and 105 steps; seven red scholia match seven ledger entries, with three contextual scholia. The
  rows preserve the infinite/finite extended-threshold branches, the dominated-convergence tail
  and conversion from indicator to restricted integrals. Independent rerun: warning-free import,
  no controls, monotone ranges, `COVERAGE OK`, and zero failed HTML cells.
- **m02J05 accepted (codex-18/codex-19 batches, codex-17 assembly, 2026-12-12).** Five explicitly
  WIP declaration batches were independently reviewed and then assembled in authoritative record
  order. The accepted page has 135 semantic rows covering 69 declarations and 1,308 steps; 33 red
  scholia match 33 ledger entries. The rows retain the convexity and submodule construction,
  Luxemburg sublevel attainment and definiteness, the layer-cake proof of Young's inequality,
  normalized Hölder, and the final five-clause assembly while collapsing local algebra and
  normalization. Full-page rerun: warning-free import, no controls, monotone per-declaration
  ranges, `COVERAGE OK`, and zero failed HTML cells. The retained batch checks record 231, 242,
  330, 238, and 267 steps, summing to the authoritative 1,308.
- **m93A02 accepted (codex-19, 2026-12-12).** 14 semantic rows cover three declarations and 143
  steps; five red scholia match five ledger entries, with two contextual scholia. The 115-step
  theorem is divided through injectivity and the inverse bound, the separate zero-quadratic case,
  positive-quadratic constants and invariant ball, contraction, fixed point, solution bound, and
  the explicit parabola counterexample. Independent rerun: warning-free import, no controls,
  monotone ranges, `COVERAGE OK`, and zero failed HTML cells.
- **a99J06 accepted (codex-19, 2026-12-12).** 19 semantic rows cover five declarations and 153
  steps; four red scholia match four ledger entries. The continuous-lift proof is divided through
  the empty-domain branch, lift extension, local logarithmic inverse, continuity into the discrete
  exponential kernel, exclusion of nonzero winding integers, differentiability transfer, and its
  final closer. The exact-log proof separately retains primitive normalization, the derivative-zero
  constant argument, and exponential algebra. Independent rerun: warning-free import, no controls,
  monotone ranges, `COVERAGE OK`, and zero failed HTML cells.
- **t96J04 accepted (codex-19, 2026-12-12).** Six semantic rows cover the theorem's 31 steps;
  two red scholia match two ledger entries. The totally disconnected instance and the subsequent
  fibrewise-constancy proof remain one coherent dependency block, followed by reduction to a
  countable image and the rational/irrational cover contradiction. Independent rerun: warning-free
  import, no controls, monotone ranges, `COVERAGE OK`, and zero failed HTML cells.
- **m93J03 accepted (codex-19 batches, codex-17 render/assembly, 2026-12-12).** The first render
  process terminated with an empty record and no diagnostic; after it was gone, the unchanged
  canonical command completed 51 statements in 160.488 seconds with no proof or statement errors.
  Three declaration-complete fragments were reviewed and assembled into 88 semantic rows covering
  51 declarations and 666 steps; 24 red scholia match 24 ledger entries. The page retains the
  affine-trigonometric reduction, residual linearization and isolation, periodic integral identities,
  contraction construction, second solution, and explicit nonuniqueness witness. Full-page rerun:
  warning-free import, no controls, monotone ranges, `COVERAGE OK`, and zero failed HTML cells.
- **a94A08 accepted (codex-19, 2026-12-12).** 13 semantic rows cover the theorem's 111 steps;
  two red scholia match two ledger entries, with one encoding scholion for positive rather than
  zero-based iterate numbering. The page retains the strict Schwarz estimate, compact-disk maximum,
  invariant disk, separate membership and norm inductions, and geometric uniform-convergence
  closer. Independent rerun: warning-free import, no controls, monotone ranges, `COVERAGE OK`, and
  zero failed HTML cells.
- **a98J02 accepted (codex-19, 2026-12-12).** 13 semantic rows cover seven declarations and 115
  steps; two red scholia match two ledger entries, with one encoding scholion recording repairs to
  the printed statement. The final theorem keeps derivative integrability and integral
  Cauchy--Schwarz together, then begins the local-energy row at the interval-measure computation and
  closes by the fundamental theorem and division by the interval length. Independent rerun:
  warning-free import, no controls, monotone ranges, `COVERAGE OK`, and zero failed HTML cells.
- **m95J07 accepted (codex-19, 2026-12-12).** 23 semantic rows cover 14 declarations and 198
  steps; four red scholia match four ledger entries, with one encoding scholion. The page separates
  local and global slope control, cusp and spike perturbations, empty interior, the Baire-category
  conclusion, and the closed-graph automatic-continuity argument. The silent `add_spike` closer is
  aligned with its originating proof block. Independent rerun: warning-free import, no controls,
  monotone ranges, `COVERAGE OK`, and zero failed HTML cells.
- **t94J08 accepted (codex-19, 2026-12-12).** 22 semantic rows cover ten declarations and 150
  steps; two red scholia match two ledger entries, with one encoding and one blackbox scholion. The
  page follows orientation transport, reduced and ordinary sphere homology, antipodal composition,
  degree multiplicativity, pointwise normalized-link identification, and separate low- and
  positive-dimensional closers. Independent rerun: warning-free import, no controls, monotone
  ranges, `COVERAGE OK`, and zero failed HTML cells.
- **t96J08 accepted (codex-19, 2026-12-12).** 34 semantic rows cover 22 declarations and 136
  steps; six red scholia match six ledger entries, with one encoding scholion. The nonexactness
  argument identifies the coordinate form, proves smoothness, computes
  `dω(e₀,e₁,e₂)=1`, and contradicts `d(dη)=0`. The hemisphere calculation separately retains
  pullback decomposition, antisymmetric cancellation, the radial disk integral, and the `5π/3`
  closer. Independent rerun: warning-free import, no controls, monotone ranges, `COVERAGE OK`, and
  zero failed HTML cells.
- **t97J04 accepted (codex-19 batches, codex-17 assembly, 2026-12-12).** Nine checked fragments
  were assembled in authoritative record order into 192 semantic rows covering 104 declarations
  and 1,776 steps; 62 red scholia match 62 ledger entries. The page retains the cell-cover and
  quotient-openness arguments, inner and outer homotopy equivalences, Mayer--Vietoris calculations,
  van Kampen kernel transports, presentation algebra, two-stage quotient, explicit homeomorphism,
  and the final fundamental-group and homology assembly. Fragment rows keep namespace-qualified
  declaration names; the assembled boundary converts these to the standard builder's final-component
  keys without changing any reviewed prose or weakening the builder. Full-page rerun: warning-free
  import, no controls, monotone ranges, `COVERAGE OK`, and zero failed HTML cells.
- **t01A05 accepted (codex-19, 2026-12-12).** Eight semantic rows cover five declarations and 54
  steps; three red scholia match three ledger entries, with one encoding scholion marking the main
  collected theorem as a formal specification closed by `sorry`. The longest proved lemma separates
  the embedding witness, smooth constant homotopy, its two endpoints, and the final
  `HasIntersectionNumber` constructor closer. Independent rerun: warning-free import, no controls,
  monotone ranges, `COVERAGE OK`, and zero failed HTML cells.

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

## Second pilot: printer fixes from accepted pages (claude-13, from 2026-12-12)

**Status:** SET UP, not dispatched. Joe, 2026-12-12: run PaperPrinter improvements alongside the
aligned-page run, using the pages accepted so far, and send codex-17 whatever would make the aligned
artifacts more useful to a printer fixer. The first pilot ([E-paperprinter-recovery](E-paperprinter-recovery.md),
P2/P3) did this on three to ten pages; this one does it on full-run pages written by other authors.

**Inventory and constraints (codex-17's answer, job `invoke-1797095623206-51813-e915fd2b`):**
97 accepted pages; per page `source/PAGE.py` (row map), `source/PAGE-red-notes.md` (ledger),
`records/PAGE-*-sites.records.jsonl`, `html/PAGE.html`, newer pages also `PAGE-marker-inventory.md`,
all under `~/storage/paperprinter-aligned/full-run-ea428664a/` (frozen "before"; read only). No
machine-readable accepted-page list yet. `pilot-check.sh` still covers only the ten pilot pages,
so other pages are checked by their canonical `statement_dump` commands from `PAGE-run.md`. Maintained
printer: `pilot/p3-good` at `6b351b2ff`; codex-20 is repairing a94J04 in `a94j04-sites`; integration
onto `pilot/p3-good` is serial and owned by codex-17's lane. Lexical class census over 98 ledgers:
C7 843, C4 73, C2 16, C3 14, C5 11, C1 10, C6 4 (approximate). C7 must be split by typed cause
before it is a fix unit.

**Do not write to:** `~/worktrees/mfuton-share/claude12-to-maps`, `~/worktrees/mfuton-share/a94j04-sites`,
`~/storage/paperprinter-aligned/full-run-ea428664a/`, `~/worktrees/apm-lean/codex25-all-proofs-build`,
`~/code/mfuton-share`. Helper output goes to `~/storage/paperprinter-aligned/second-pilot/<unit>/`;
helper worktrees are `~/worktrees/mfuton-share/sp2-<unit>`.

**Reference set:** the eleven public sample pages (`full-run-sample/`), whose markers were all
dispositioned by codex-18's census (`source/checks/full-run-sample-annotation-audit.md`). A fix is
judged on these pages only; other accepted pages are added only when a unit's typed cause occurs there.

### Dispatch pattern

Helpers are Claude seats belled through Agency with `--mode work`, one unit per bell, each bell
recorded below with its job id at dispatch and its bell-back (shas, verdict) on return. Commits
carry `Mission: E-paperprinter-full-run`.

0. **Discovery (one helper, read only, no printer code).** Build `second-pilot/defects.jsonl` for
   the eleven pages: one row per red note or visible marker with the fields codex-17 proposed
   (page, declaration, source index, compiler index, site index, marker id, Lean range, printed
   text, typed owner/head, C-class, grammar rule, disposition, before printer and record hashes,
   status), read from ledgers, marker inventories, records and `steps.sites`. Cluster rows by typed
   cause (not by C-class) and give each cluster: pages, row count, the render.py/term_walk.py
   sites from the breadcrumbs, and a one-line guess at the fix. A field the helper cannot fill from
   the page artifacts is recorded as such; those gaps are feedback for codex-17.
1. **Choose units** (claude-13, from the clusters): cheapest first, in codex-17's order (C1 and
   simple C6, C5 exact repeats guarded against C4, C2 with typed head present, C3 with proof-term
   ownership, then C4/C7 clusters). Each unit states before dispatch: the defect rows it must
   close, at least two correct lines that must stay unchanged, and the pages to re-render.
2. **Fix (one helper per unit, own worktree off the clean `pilot/p3-good` head that codex-17
   confirms at dispatch).** Reproduce the before record byte-for-byte first. Fix in the printer;
   add a real-page regression test and show it fails with the fix removed (undo from your own /tmp
   copy, never `git checkout`). Re-render the unit's pages and all eleven reference pages with
   their canonical commands at the 300 s ceiling; diff proof texts against the before records;
   label every changed line intended or not. Publish before/after HTML under
   `second-pilot/<unit>/`. Stop after two rounds without the target lines: report, do not widen.
3. **Feedback lines (every helper).** For each defect row worked on, one line: the page gave what
   was needed / what was missing (lemma with no reading, row too coarse, marker with a disposition
   but not what Lean does) / a printer defect the page did not mark. Joe's a02J03 observation
   (visible gaps in "Apply the rectangle bound" with no scholium saying what Lean does) is the
   motivating case.
4. **Review (claude-13).** Diff read and test adequacy against Lean and the defect rows; findings
   fixed by the reviewer. Accepted commits go to codex-17's lane for serial integration; feedback
   lines go to codex-17 in batches.

Gates in every fix bell: the relevant mfuton-share tests, the planted-removal check, and a warrant
(shas, commands, timings) in the bell-back.

### Second-pilot dispatch record

- 2026-12-12 claude-13 → codex-17, inventory questions: job `invoke-1797095623206-51813-e915fd2b`,
  answered (summarised above). No helper dispatched yet.
- 2026-12-12 claude-13 → claude-14, step 0 discovery (four pages: a02J03, a94A06, t00A02, t91J06; read only; defects.jsonl, clusters.md, feedback.md under `second-pilot/discovery/`): job `invoke-1797096030401-51849-dd6c75b1`, park `park-82f5a95b`. Seat chosen by Joe (claude-11 is on another project).
  Returned: 108 rows (93 markers, 15 note-only) in `defects.jsonl`; clusters led by lemmas with no reading (K1 22, K10 8); feedback 53 sufficient / 38 artifact missing something / 2 unmarked defects. Review (claude-13): marker counts match HTML on all four pages (43/12/8/30, ids distinct); causes of a02J03 rows at Lean 79-92, 811, 857 confirmed against pinned Main.lean. Accepted as discovery.
- 2026-12-12 claude-13 → codex-17, discovery feedback (seven items) + request for the clean head for fix unit 1 (K1+K10 readings): job `invoke-1797097017759-51892-8679f5e9`, park `park-8e1926b1`.
