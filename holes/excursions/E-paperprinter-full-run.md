# E-paperprinter-full-run — produce aligned proofs and improve printing in batches

**Status:** ACTIVE — Joe approved the 468-page pilot-associated run contract on 2026-12-12;
aligned-page batching and full-set checker promotion are starting.

**Predecessor:** [E-paperprinter-recovery](E-paperprinter-recovery.md), closed after Joe accepted the [ten-page pilot](https://zone.hyperreal.enterprises/wip/paperprinter-aligned/pilot10/). The published pilot was built from mfuton-share `ea428664a51eae7b34f16eca77a5751e59d5bdb6` (`pilot/p3-good`) with robformat-8; see futon3c `7fbef92aa` for the publication record. This is pilot evidence, not a corpus or prospective holdout result.

## Before starting

Record the intended full-run page/module manifest, the exact printer and Lean source revisions, the typed proof export and library/goal-value inputs, and the output/staging location. The pilot pins are examples, not a decision about the full-run inputs. Specify how the checker will use and verify the same manifest and input pins: its current `pilot_pages.json` names ten pages, and its cached base index is looked up by SHA. Do not mistake an old ten-page index for coverage of the full set. No full manifest, tool changes, corpus render, or job dispatch is authorized by this handoff alone.

### Full-run contract (approved by Joe, 2026-12-12)

- **Pages (manifest conflict corrected 2026-12-12):** the 468 problem ids in
  `~/storage/paperprinter-corpus/all-shuffled.txt`, SHA-256
  `3cdf9e194dbbe50b97420377740fdd22f5c1b727e398e6a0392b344c046325a5`.
  This is the established PaperPrinter competition corpus. It does not silently expand to every
  directory under `apm-lean/problems`: twelve other top-level problems have no typed export and
  several contain admitted library boundaries; `m98J02/out-of-competition` is also excluded.
  The current `apm-lean/README.md` is the authority for the 19 incomplete problems:
  `t00A03`, `t00J05`, `t01A05`, `t01J01`, `t01J05`, `t02A08`, `t03J01`, `t03J03`,
  `t03J05`, `t91A01`, `t94J07`, `t96J06`, `t97A05`, `t97A06`, `t97J02`, `t98A06`,
  `t99A04`, `t99J03`, and `a97A07`. This is an explicit maintained table, not a keyword
  search. A bounded table parse found exactly 19 entries, and all 19 occur in the supplied
  468-line list. Thus that list is the competition corpus, not the completed-proof manifest; the
  intended completed-proof scope has 449 pages. Its derived manifest is
  `~/storage/paperprinter-aligned/full-run-ea428664a/completed-449.txt`, SHA-256
  `b2e4c50fccad137ac83b47c616f59781a03e4ce1c035e63ce64bac4a051394e2`; it has 449
  lines and zero overlap with the persisted exclusion list
  `incomplete-19-from-apm-lean-README.txt` (SHA-256
  `c24b7184daecbffd68f7dbc2139339da034cee71a32249c26d527a3dac56c9fd`). Use this
  manifest for subsequent page dispatch and checker indexing. Pages already made for one of the 19
  are checked partial artifacts, not accepted full-run pages.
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
3. Write red `defect` scholia only for misleading or missing content in the pinned printed proof; quote the passage or locate the omission and say what Lean actually does. Use `blackbox` (blue) for cited lemma content, `divergence` (amber) for a different harvested route, and `encoding` (violet) for differences between the problem and the formal statement. Deliver a separate red-note list with Lean line, printed words or omission, and the C1–C8 category from `~/storage/paperprinter-aligned/red-note-catalogue.md`. Inventory every visible printer `[gap ...]` marker on the staged page. Each marker must either have a mathematically specific red scholium on its narrow row or an explicit review receipt explaining why it is not a printer defect (for example, duplicate evidence for one annotated omission). Red page/ledger one-to-one is necessary but does not establish this gap-accounting converse.
4. On the staged page, run `covcheck.py` and require `COVERAGE OK`; read `rowcheck.py`'s listing against `Main.lean`, including the red-note line references; audit visible-gap accounting; run `build_aligned.py PAGE.py PAGE.html` from a writable staging cwd and require **zero failed cells**. Coverage alone missed rows placed beside the wrong Lean lines in the pilot, and red one-to-one alone missed visible gaps that no scholium assessed. Deliver row map, notes, gap-accounting receipt, HTML, check outputs, and start/finish times. Keep the initial HTML and records as the before version when a fix is accepted.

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
- **t01A05 page gated but acceptance withdrawn (codex-19, corrected 2026-12-12).** Eight semantic rows cover five declarations and 54
  steps; three red scholia match three ledger entries, with one encoding scholion marking the main
  collected theorem as a formal specification closed by `sorry`. The longest proved lemma separates
  the embedding witness, smooth constant homotopy, its two endpoints, and the final
  `HasIntersectionNumber` constructor closer. Independent rerun: warning-free import, no controls,
  monotone ranges, `COVERAGE OK`, and zero failed HTML cells. Those gates establish alignment of
  the rendered material, not eligibility for the completed-problem manifest. The page artifacts
  are retained as a checked partial and must not count toward full-run completion.
- **t97J06 accepted (codex-18, 2026-12-12).** 22 explicit semantic rows cover nine
  declarations and 65 steps; two red scholia match two ledger entries. The page retains the
  determinant computation, the inner cosine antiderivative and its periodic endpoint evaluation,
  while collapsing the intervening algebraic normalization. Independent check: the page imports
  warning-free, is present in `completed-449.txt` and absent from the 19 exclusions, has no control
  characters or nonmonotone ranges, reports `COVERAGE OK`, and builds 163,203-byte HTML with zero
  failed cells.
- **t93J06 accepted (codex-18, 2026-12-12).** Two explicit semantic rows cover the sole
  declaration's 15 steps, with no red defects. The first row derives the contradiction on
  `S²`; the second derives the corresponding `S⁴` contradiction and closes the stated conjunction.
  Independent check: the page imports warning-free, is present in `completed-449.txt` and absent
  from the 19 exclusions, has no control characters or nonmonotone ranges, reports `COVERAGE OK`,
  and builds 12,573-byte HTML with zero failed cells.
- **t99J02 accepted (codex-19 batches, codex-17 assembly, 2026-12-12).** Seven checked
  declaration fragments were assembled and sorted by Lean source position into 180 semantic rows
  covering 62 declarations and 1,749 steps; 66 red scholia match 66 ledger entries. The rows retain
  the polygon-relation cases, homology computation, half-disk and collar constructions, edge lifts,
  quotient homeomorphism, connected-sum realization, and the final five-clause theorem while
  collapsing local coordinate normalization. A first HTML conversion had one transient
  `latexml-oxide` process failure; the exact sentence converted successfully unchanged, and the
  unchanged full rebuild passed. Final gates: warning-free import, no controls, monotone
  declaration-local ranges, `COVERAGE OK`, and 2,822,376-byte HTML with zero failed cells.
- **t91A07 accepted (codex-19, 2026-12-12).** Eight explicit semantic rows cover two
  declarations and 68 steps; three red scholia match three ledger entries, with two encoding
  scholia. The rows retain the earlier encoding's obstruction argument and the repaired theorem's
  construction, with both final closers stated explicitly. Independent check: the page imports
  warning-free, is present in `completed-449.txt` and absent from the 19 exclusions, has no control
  characters or nonmonotone ranges, reports `COVERAGE OK`, and builds 96,834-byte HTML with zero
  failed cells.
- **m95J04 accepted (codex-19, 2026-12-12).** 47 explicit semantic rows cover 31
  declarations and 425 steps, with no red defects. The page preserves the declaration-local
  mathematical transitions and every closer; its row review corrected initial endpoints that
  extended into following documentation or definitions. Independent check: the page imports
  warning-free, is present in `completed-449.txt` and absent from the 19 exclusions, has no control
  characters or nonmonotone ranges, reports `COVERAGE OK`, and builds 675,739-byte HTML with zero
  failed cells.
- **m01J02 accepted (codex-19, 2026-12-12).** Six explicit semantic rows cover the sole
  declaration's 92 steps, with no red defects and one encoding scholion. The rows retain the
  projection setup, both directions of the sum and product criteria, and the final intersection
  implication, with every closer included. Independent check: the page imports warning-free, is
  present in `completed-449.txt` and absent from the 19 exclusions, has no control characters or
  nonmonotone ranges, reports `COVERAGE OK`, and builds 167,882-byte HTML with zero failed cells.
- **t95A02 accepted (codex-19, 2026-12-12).** Two explicit semantic rows cover the sole
  declaration's ten steps, with no red defects and one encoding scholion. The rows construct
  properness from closedness and compact fibres, then apply compact-preimage preservation to the
  compact codomain and state the closer. Independent check: the page imports warning-free, is
  present in `completed-449.txt` and absent from the 19 exclusions, has no control characters or
  nonmonotone ranges, reports `COVERAGE OK`, and builds 13,332-byte HTML with zero failed cells.
- **a95J07 accepted (codex-19, 2026-12-12).** Eight explicit semantic rows cover five
  declarations and 117 steps, with no red defects and three contextual scholia. The 102-step Vitali
  proof is divided into the empty-family case, selection and enumeration, disjointness, and
  fivefold coverage; every declaration closer is retained. Independent check: the page imports
  warning-free, is present in `completed-449.txt` and absent from the 19 exclusions, has no control
  characters or nonmonotone ranges, reports `COVERAGE OK`, and builds 133,955-byte HTML with zero
  failed cells.
- **a02J01 accepted (codex-19, 2026-12-12).** 13 explicit semantic rows cover five
  declarations and 112 steps, with no red defects and two encoding scholia. The rows retain
  measurable square-root factors, `L²` membership, Hölder, pointwise squaring, product
  integrability, Fubini, column domination, `Tu ∈ L²`, and the final norm comparison. Independent
  check: the page imports warning-free, is present in `completed-449.txt` and absent from the 19
  exclusions, has no control characters or nonmonotone ranges, reports `COVERAGE OK`, and builds
  251,088-byte HTML with zero failed cells.
- **t92J05 blocked at render (codex-19, 2026-12-12).** The canonical render produced 88
  successful declarations and 993 steps, but declaration record 37,
  `apm_t92J05_twoOpen_simplyConnectedRight_kernel_aux_ker_le_aux_factor`, hit the fixed
  300-second proof timeout (`300.133s`) and has no printable proof steps. The pinned 89-record
  JSONL and failure run log are preserved. No alignment, timeout increase, workaround, or
  acceptance claim was made; this page requires a printer-performance investigation before exact
  coverage is possible.
- **a03J03 blocked at render (codex-19, 2026-12-12).** The sole canonical render
  completed two declarations but `convolution_tendsto_zero` hit the fixed 300-second proof timeout
  (`300.028s`). The three-record JSONL, render output, and blocked run record are preserved. No
  retry, timeout increase, alignment source, HTML, workaround, or acceptance claim was made; exact
  coverage requires a printer-performance investigation.
- **t92J05 and a03J03 render blockers repaired on the advanced pin (codex-21,
  2026-12-12).** Commit `bcdbf58320` on authoritative `apm-lean/master`, represented by pinned
  lineage commit `736c6f3f19`, factors each oversized proof term into a proof definition while
  preserving theorem statements and obligations. Under the unchanged 300-second ceiling,
  `convolution_tendsto_zero` fell from 300.028s to 0.045s and the t92 auxiliary factor proof from
  300.133s to 0.469s; complete canonical renders now contain 3/3 and 89/89 clean records. Their
  new records are stored with the `736c6f3f19` pin in their filenames. This clears the underlying
  performance defect but does not silently mix the advanced-pin records into the frozen
  `full-run-ea428664a` acceptance set; page alignment awaits an explicit pin-integration decision.
- **t92J05 repaired-pin WIP batch 00 checked (codex-21, 2026-12-12).** The repaired record
  contains 89 unique declarations, 1,005 authoritative `steps["sites"]` entries, and zero `error`
  or `proof_error`. A declaration-complete fragment covers authoritative indices 0–25 with 26
  declarations, 42 explicit semantic rows, and 295 sites; ten red scholia match ten ledger
  entries. Exact local coverage, step monotonicity, source bounds, every closer, warning-free
  import, text checks, and the 337-line pinned-source rowcheck pass. Historical and repaired
  records remain unchanged. This is banked WIP, not page acceptance; indices 26–88 remain with 63
  declarations and 710 sites.
- **t92J05 repaired-pin WIP batch 01 checked (codex-21, 2026-12-12).** The second
  declaration-complete fragment takes the first 35 declarations in the remaining pinned source
  order, represented by noncontiguous compiler indices, and covers exactly 300 authoritative sites
  in 50 semantic rows. Eleven red scholia match eleven ledger entries. The complete 89-record audit,
  exact identity joins and local coverage, closer review, warning-free import, text and monotonicity
  checks, and 350-line `Main.lean` rowcheck pass. Batch 00 and both records remain byte-identical.
  This is banked WIP, not page acceptance; 28 source-ordered declarations and 410 sites remain.
- **t92J05 repaired-pin WIP batch 02 checked (codex-21, 2026-12-12).** The third
  declaration-complete fragment covers source-order positions 35–52: 18 declarations, 30 semantic
  rows, and 194 authoritative sites, joined from noncontiguous compiler indices by exact identity.
  Six red scholia match six ledger entries. Complete record audit, exact local coverage, closer
  review, warning-free import, text and monotonicity checks, and the 224-line pinned-source rowcheck
  pass. Batches 00–01 and both records remain byte-identical. This is banked WIP, not page
  acceptance; source-order positions 53–62 remain with ten declarations and 216 sites.
- **t92J05 final repaired-pin WIP batch 03 checked (codex-21, 2026-12-12).** The final
  declaration-complete fragment covers source-order positions 53–62: ten declarations, 22
  mathematical rows, and 216 sites. Its 163-site outer-equivalence declaration is split into
  eleven Lean-local mathematical transitions. All four visible gaps have distinct specific red
  scholia and ledger entries. Complete record, identity, coverage, closer, import, text,
  monotonicity, TeX, 238-line rowcheck, Lean-route, and preservation gates pass. Across batches
  00–03, all 89 declarations and 1,005 authoritative sites are accounted for. The fragments remain
  WIP until full-page assembly and cross-boundary review.
- **t92J05 assembly passes mechanical gates but annotation receipts require reader-quality
  repair (codex-17 review, 2026-12-12).** Assembly reports 89 declarations, 144 rows, 1,005 sites,
  34 red scholia, and zero failed or missing HTML cells. However, independent inspection of the 56
  visible-gap receipts found many generic declarations that some note on the same declaration
  accounts for a marker, without identifying the mathematical fact or a grounded non-defect/
  duplicate disposition. That does not satisfy the strengthened gap-accounting converse. The page
  is therefore withheld from the public spot-check sample pending a marker-to-specific-note audit;
  mechanical success is preserved but final reader-quality acceptance is deferred.
- **t92J05 reaccepted after marker-specific annotation repair (codex-21, 2026-12-12).** The
  generic receipt scheme is retracted. All 56 visible markers now have exact dispositions: 50 are
  covered by 38 mathematically specific red scholia, consolidated only when they expose the same
  underlying fact, and six `B4.1` connector-endpoint aliases have a grounded non-red disposition
  because they introduce no assertion or obligation. No row boundary or Lean-route prose changed;
  batches and records remain byte-identical. Full 89-declaration/1,005-site coverage, error,
  closer, import, text, order, TeX, 1,149-line rowcheck, annotation, preservation, and HTML gates
  pass. Rebuilt HTML is 1,773,621 UTF-8 bytes with zero failed or missing cells. Its public
  spot-check copy is byte-identical (SHA-256
  `9d6445ac738dabfd1e83720f544a0a23584b58c0ac7a695d4a21c259440616a4`) and returns HTTP 200.
- **a03J03 accepted on the advanced source pin (codex-19, 2026-12-12).** Six explicit
  semantic rows cover three exact declarations and all 42 authoritative `steps["sites"]`
  entries; two red scholia match two ledger entries and there are no encoding scholia. The
  historical timeout record and repaired record remain preserved. The prior and advanced
  `Main.lean` files are not byte-identical, so the accepted artifacts explicitly name advanced
  Lean pin `736c6f3f19` rather than claiming frozen-source equivalence. Exact inventory, both error
  fields, warning-free import, coverage, text, ordering, personal closer review, printer
  provenance, and final artifact audits pass. Standard HTML is 51,346 bytes with zero failed or
  missing cells.
- **t00A04 blocked at render (codex-19, 2026-12-12).** An initially premature render was
  archived, then one fresh canonical render ran naturally under the fixed 300-second policy. Audit
  found `proof_error: timeout` on record 65, `t00A04_relativeMV_middle_aux_small_quotient_exact_literal`,
  and record 106, `t00A04_relativeMV_injective_aux_small_quotient_kernel`; the latter has no proof
  or sites. Five checked WIP fragments covering indices 0–96 remain banked, but no further
  authoring, full-page coverage, HTML, or acceptance is valid until printer performance is fixed.
  No timeout increase or retry was made after the authoritative timeouts were identified.
- **m93J06 accepted (codex-19 batches, codex-17 assembly, 2026-12-12).** Twelve checked
  declaration fragments were assembled and sorted by Lean source position into 211 semantic rows
  covering 122 declarations and 3,114 steps, with no red defects. The page retains local-flow
  propagation, compact-state uniqueness, extension and gluing, Gronwall bounds, Hölder and
  Lipschitz estimates, Picard constructions, power-field formulas, globalisation, smooth
  dependence, and every closer while collapsing normalization. Full-page gates: warning-free
  import, no controls, monotone declaration-local ranges, `COVERAGE OK`, and 4,229,066-byte HTML
  with zero failed cells. The original HTML process was allowed to finish beyond the first
  observation window; no duplicate build was started.
- **t00J04 accepted (codex-19, 2026-12-12).** 13 explicit semantic rows cover three
  declarations and 49 steps; five red scholia match five ledger entries, with one encoding
  scholion. The corrected rows separate statements, definitions, coordinate smoothness, `d² = 0`,
  the bump plateau, derivative transfer, and every closer; an initial broad mapping was rejected
  before build. Independent check: the page imports warning-free, is present in
  `completed-449.txt` and absent from the 19 exclusions, has no control characters or nonmonotone
  ranges, reports `COVERAGE OK`, and builds 86,813-byte HTML with zero failed cells.
- **t02A05 accepted (codex-19, 2026-12-12).** 42 explicit semantic rows cover 30
  declarations and 205 steps; 13 red scholia match 13 ledger entries. The 70-step polar transport
  is divided through disk encoding, indicator conversion, coordinate and polar-domain transport,
  and inside/outside radial cases; oriented coefficients, radial FTC, centered moment, bridge,
  quadratic minimum, and final closers remain separate. Independent check: the page imports
  warning-free, is present in `completed-449.txt` and absent from the 19 exclusions, has no control
  characters or nonmonotone ranges, reports `COVERAGE OK`, and builds 517,856-byte HTML with zero
  failed cells.
- **m93J05 accepted (codex-19 batches, codex-17 assembly, 2026-12-12).** Ten checked
  declaration fragments were assembled and sorted by Lean source position into 270 semantic rows
  covering 98 declarations and 2,758 steps, with no red defects. The page retains Fourier
  truncation and Parseval, weak compactness and diagonal extraction, `L¹`/`Lᵖ` limit
  representations, clipping and step approximation, coercivity and lower semicontinuity,
  minimizing sequences, stationarity, and every closer while collapsing normalization. Full-page
  gates: warning-free import, no controls, monotone declaration-local ranges, `COVERAGE OK`, and
  4,602,888-byte HTML with zero failed cells. The original HTML process completed beyond the first
  observation window; no duplicate build was started.
- **t00A05 accepted (codex-19 batches, codex-17 assembly, 2026-12-12).** Thirteen checked
  declaration fragments were assembled and sorted by Lean source position into 417 semantic rows
  covering 159 declarations and 3,370 steps, with no red defects. The page retains the square
  perimeter and angular-density telescopes, cut-dependent corner ordering, radialisation and chart
  arguments, coordinate nonvanishing, strict monotonicity, axis crossings, signed-area density,
  frontier homeomorphism, and every closer while collapsing normalization. Full-page gates:
  warning-free import, no controls, monotone declaration-local ranges, `COVERAGE OK`, and
  5,728,567-byte HTML with zero failed cells. The original HTML process completed beyond the first
  observation window; no duplicate build was started.
- **m02A06 accepted (codex-19 batches, codex-17 assembly, 2026-12-12).** Five checked
  declaration fragments were assembled and sorted by Lean source position into 150 semantic rows
  covering 115 declarations and 1,327 steps, with no red defects. The page retains Green-transform
  bounds and splitting, weighted ODE identities, contraction and fixed-point construction,
  integrability and tail estimates, derivative decay, finite and infinite Green formulas,
  existence and uniqueness, and every closer while collapsing normalization. Full-page gates:
  warning-free import, no controls, monotone declaration-local ranges, `COVERAGE OK`, and
  2,110,136-byte HTML with zero failed cells.
- **a95A08 accepted (codex-19, 2026-12-12).** 20 explicit semantic rows cover four
  declarations and 133 steps; five red scholia match five ledger entries, with one contextual
  scholion. The page retains the mean-value estimate, inverse-map analyticity, Schwarz equality,
  rotation recovery, identity-theorem continuation, and strict-length contradiction. An initial
  inverse-proof ordering mismatch was corrected before the final review. Independent check: the
  page imports warning-free, is present in `completed-449.txt` and absent from the 19 exclusions,
  has no control characters or nonmonotone ranges, reports `COVERAGE OK`, and builds 197,790-byte
  HTML with zero failed cells.
- **b94A01 accepted (codex-19, 2026-12-12).** 22 explicit semantic rows cover five
  declarations and 245 steps; five red scholia match five ledger entries. The page retains cyclic
  automorphism transport, the two order-two actions, Sylow normality, complement and semidirect
  product structure, exclusion of trivial conjugation, inversion, the final product calculation,
  and every closer. Independent check: the page imports warning-free, is present in
  `completed-449.txt` and absent from the 19 exclusions, has no control characters or nonmonotone
  ranges, reports `COVERAGE OK`, and builds 390,570-byte HTML with zero failed cells.
- **b97A04 accepted (codex-19, 2026-12-12).** 12 explicit semantic rows cover five
  declarations and 66 steps; two red scholia match two ledger entries, with two contextual
  scholia. The page retains finite generation from a cyclic span, Schur/scalar endomorphisms,
  faithful Burnside representation via density, transport of simple Artinian structure, isotypic
  decomposition, and the collected closer. Independent check: the page imports warning-free, is
  present in `completed-449.txt` and absent from the 19 exclusions, has no control characters or
  nonmonotone ranges, reports `COVERAGE OK`, and builds 97,659-byte HTML with zero failed cells.
- **m94A04 accepted (codex-19, 2026-12-12).** 19 explicit semantic rows cover 11
  declarations and 157 steps; two red scholia match two ledger entries. The page retains both
  Hölder exponent identities, square and cube representatives and norm bounds, finite-measure
  downgrade, operator construction, bounded linearization, cubic remainder identity,
  epsilon–delta estimate, and the collected closer. Independent check: the page imports
  warning-free, is present in `completed-449.txt` and absent from the 19 exclusions, has no control
  characters or nonmonotone ranges, reports `COVERAGE OK`, and builds 398,059-byte HTML with zero
  failed cells.
- **b95J03 accepted (codex-19, 2026-12-12).** Ten explicit semantic rows cover three
  declarations and 100 steps; one red scholion matches one ledger entry. The page retains
  uniqueness of the tensor multiplication representation, range/kernel dimension, the two
  explicit complex kernel vectors, coordinate linear independence, subtype transport, dimension
  two, and the basis closer. Independent check: the page imports warning-free, is present in
  `completed-449.txt` and absent from the 19 exclusions, has no control characters or nonmonotone
  ranges, reports `COVERAGE OK`, and builds 178,454-byte HTML with zero failed cells.
- **b96J04 accepted (codex-19, 2026-12-12).** 39 explicit semantic rows cover 28
  declarations and 167 steps; two red scholia match two ledger entries, alongside two encoding
  notes and one black-box note. The final rowcheck was corrected at five execution-local step
  placements before acceptance. Independent check: the page imports warning-free, is present in
  `completed-449.txt` and absent from the 19 exclusions, has no control characters or nonmonotone
  ranges, reports `COVERAGE OK`, and builds 292,987-byte HTML with zero failed cells.
- **t97A04 accepted (codex-19, 2026-12-12).** 19 explicit semantic rows cover 12
  declarations and 88 steps; there are no red defects or ledger entries, and three black-box
  scholia identify imported mathematical facts. Independent check: the page imports warning-free,
  is present in `completed-449.txt` and absent from the 19 exclusions, has no control characters or
  nonmonotone ranges, reports `COVERAGE OK`, and builds 127,508-byte HTML with zero failed cells.
- **m99A03 accepted (codex-19, 2026-12-12).** 18 explicit semantic rows cover ten
  declarations and 75 steps; one red scholion matches one ledger entry, alongside one encoding
  scholion. Two overlapping render invocations initially produced a malformed records file; that
  artifact was rejected, both processes were allowed to finish, and one fresh render with unchanged
  inputs produced exactly ten independently parsed JSONL records. The accepted page imports
  warning-free, is present in `completed-449.txt` and absent from the 19 exclusions, has no control
  characters or nonmonotone ranges, reports `COVERAGE OK`, and builds 117,478-byte HTML with zero
  failed cells.
- **a93A04 accepted (codex-19, 2026-12-12).** 30 explicit semantic rows cover six
  declarations and 231 steps; one red scholion matches one ledger entry. A single monitored render
  process produced six independently parsed JSONL records. The page imports warning-free, is
  present in `completed-449.txt` and absent from the 19 exclusions, has no control characters or
  nonmonotone ranges, reports `COVERAGE OK`, and builds 352,597-byte HTML with zero failed cells.
- **a01J02 accepted (codex-19, 2026-12-12).** Five explicit semantic rows cover four
  declarations and 27 steps; there are no red defects or ledger entries, alongside two encoding
  scholia. A single monitored render process produced four independently parsed JSONL records. The
  page imports warning-free, is present in `completed-449.txt` and absent from the 19 exclusions,
  has no control characters or nonmonotone ranges, reports `COVERAGE OK`, and builds 31,847-byte
  HTML with zero failed cells.
- **a93J02 accepted (codex-19, 2026-12-12).** 13 explicit semantic rows cover four
  declarations and 62 steps; eight red scholia match eight ledger entries. A single monitored
  render process produced four independently parsed JSONL records. The page imports warning-free,
  is present in `completed-449.txt` and absent from the 19 exclusions, has no control characters or
  nonmonotone ranges, reports `COVERAGE OK`, and builds 114,432-byte HTML with zero failed cells.
- **m94A03 accepted (codex-19, 2026-12-12).** 66 explicit semantic rows cover 41
  declarations and 661 printer steps; one red scholion matches one ledger entry. Two independently
  checked WIP fragments were assembled without modification (SHA-256 `2e714a94...` and
  `0146e1f9...`), then cross-boundary reviewed. A misleading raw-record count was rejected: the
  full coverage checker independently confirms 661 authoritative `steps["sites"]` entries versus
  632 execution nodes in `steps["x"]`; the 29-site difference is deferred/silent printer output.
  The page imports warning-free, is present in `completed-449.txt` and absent from
  the 19 exclusions, has no control characters or nonmonotone ranges, reports `COVERAGE OK`, and
  builds 1,036,597-byte HTML with zero failed cells.
- **t94J11 accepted (codex-19, 2026-12-12).** Three explicit semantic rows cover one
  declaration and seven authoritative printer sites; one red scholion matches one ledger entry.
  One canonical render produced one independently parsed record. The page imports warning-free,
  is present in `completed-449.txt` and absent from the 19 exclusions, has no control characters or
  nonmonotone ranges, reports `COVERAGE OK`, and builds 15,102-byte HTML with zero failed cells.
- **a96A01 accepted (codex-19, 2026-12-12).** 41 explicit semantic rows cover ten
  declarations and 318 authoritative printer sites; nine red scholia match nine ledger entries.
  The 284-site batch was preserved byte-for-byte, and the remaining 34-site declaration was
  separately checked before assembly and cross-boundary review. The page imports warning-free, is
  present in `completed-449.txt` and absent from the 19 exclusions, has no control characters or
  nonmonotone ranges, reports `COVERAGE OK`, and builds 521,411-byte HTML with zero failed cells.
- **a97A01 accepted (codex-19, 2026-12-12).** 41 explicit semantic rows cover 24
  declarations and 436 authoritative printer sites; nine red scholia match nine ledger entries.
  The 296-site batch was preserved byte-for-byte, and the remaining seven declarations and 140
  sites were separately checked before assembly and cross-boundary review. The page imports
  warning-free, is present in `completed-449.txt` and absent from the 19 exclusions, has no control
  characters or nonmonotone ranges, reports `COVERAGE OK`, and builds 648,388-byte HTML with zero
  failed cells.
- **a95J01 accepted (codex-19, 2026-12-12).** 13 explicit semantic rows cover six
  declarations and 184 authoritative printer sites; two red scholia match two ledger entries,
  alongside two encoding scholia. One canonical render produced six independently parsed records.
  The page imports warning-free, is present in `completed-449.txt` and absent from the 19
  exclusions, has no control characters or nonmonotone ranges, reports `COVERAGE OK`, and builds
  202,766-byte HTML with zero failed cells.
- **t99A03 accepted (codex-19, 2026-12-12).** 21 explicit semantic rows cover 13
  declarations and 193 authoritative printer sites; 12 red scholia match 12 ledger entries. One
  canonical render produced 13 independently parsed records. The page imports warning-free, is
  present in `completed-449.txt` and absent from the 19 exclusions, has no control characters or
  nonmonotone ranges, reports `COVERAGE OK`, and builds 337,472-byte HTML with zero failed cells.
- **t01A02 accepted (codex-19, 2026-12-12).** 42 explicit semantic rows cover 25
  declarations and 513 authoritative printer sites; 18 red scholia match 18 ledger entries. The
  222-site and 291-site fragments were independently checked, assembled unchanged, and reviewed
  across their boundary. The page imports warning-free, is present in `completed-449.txt` and absent
  from the 19 exclusions, has no control characters or nonmonotone ranges, reports `COVERAGE OK`,
  and builds 737,986-byte HTML with zero failed cells.
- **m03J02 accepted (codex-19, 2026-12-12).** 40 explicit semantic rows cover 28
  declarations and 520 authoritative printer sites; 19 red scholia match 19 ledger entries. The
  276-site and 244-site fragments were independently checked, assembled unchanged, and reviewed
  across their boundary. The page imports warning-free, is present in `completed-449.txt` and absent
  from the 19 exclusions, has no control characters or nonmonotone ranges, reports `COVERAGE OK`,
  and builds 591,486-byte HTML with zero failed cells.
- **a96J04 accepted (codex-19, 2026-12-12).** 28 explicit semantic rows cover 16
  declarations and 314 authoritative printer sites; nine red scholia match nine ledger entries.
  The 297-site fragment was preserved unchanged, and the remaining 17-site declaration was
  separately checked before assembly and cross-boundary review. The page imports warning-free, is
  present in `completed-449.txt` and absent from the 19 exclusions, has no control characters or
  nonmonotone ranges, reports `COVERAGE OK`, and builds 291,480-byte HTML with zero failed cells.
- **m97A02 accepted (codex-19, 2026-12-12).** 33 explicit semantic rows cover 22
  declarations and 248 authoritative printer sites; the page and ledger contain no red defects.
  One canonical render produced 22 independently parsed records. The page imports warning-free,
  is present in `completed-449.txt` and absent from the 19 exclusions, has no control characters or
  nonmonotone ranges, reports `COVERAGE OK`, and builds 390,674-byte HTML with zero failed cells.
- **b01A01 accepted (codex-19, 2026-12-12).** Four explicit semantic rows cover one
  declaration and 21 authoritative printer sites; there are no red defects, alongside one encoding
  scholion. Personal review separated the non-pth-power irreducibility case from the perfect-field
  argument before all gates were rerun. The page imports warning-free, is present in
  `completed-449.txt` and absent from the 19 exclusions, has no control characters or nonmonotone
  ranges, reports `COVERAGE OK`, and builds 28,607-byte HTML with zero failed cells.
- **b93A01 accepted (codex-19, 2026-12-12).** 20 explicit semantic rows cover seven
  declarations and 232 authoritative printer sites; 12 red scholia match 12 ledger entries,
  alongside one encoding scholion. Personal review kept the deferred index calculation within its
  coherent abelian setup and checked every closer. The page imports warning-free, is present in
  `completed-449.txt` and absent from the 19 exclusions, has no control characters or nonmonotone
  ranges, reports `COVERAGE OK`, and builds 294,179-byte HTML with zero failed cells.
- **m93J07 accepted (codex-19, 2026-12-12).** 59 explicit semantic rows cover 45
  declarations and 443 authoritative printer sites; 17 red scholia match 17 ledger entries. The
  295-site and 148-site fragments were independently checked, assembled unchanged, and reviewed
  across their boundary; two final ranges were narrowed to exclude trailing blank lines before all
  gates were rerun. The page imports warning-free, is present in `completed-449.txt` and absent from
  the 19 exclusions, has no control characters or nonmonotone ranges, reports `COVERAGE OK`, and
  builds 698,908-byte HTML with zero failed cells.
- **m94J04 accepted (codex-19, 2026-12-12).** 38 explicit semantic rows cover 26
  declarations and 242 authoritative printer sites; ten red scholia match ten ledger entries.
  After a full authoring unit exceeded the execution window, the untouched semantic work was
  recursively divided into six declaration-complete fragments of 3, 39, 42, 31, 64, and 63 sites.
  Each fragment was checked and preserved unchanged before cross-boundary assembly. The page
  imports warning-free, is present in `completed-449.txt` and absent from the 19 exclusions, has no
  control characters or nonmonotone ranges, reports `COVERAGE OK`, and builds 449,590-byte HTML
  with zero failed cells.
- **t99J01 accepted (codex-19, 2026-12-12).** 26 explicit semantic rows cover 22
  declarations and 130 authoritative printer sites; seven red scholia match seven ledger entries.
  The page separates the connected-cover Schreier argument, component-inclusion bijectivity,
  restricted-cover sheet count, and arbitrary-component reduction at their mathematical
  transitions. It imports warning-free, is present in `completed-449.txt` and absent from the 19
  exclusions, has no control characters or nonmonotone ranges, reports `COVERAGE OK`, and builds
  229,151-byte HTML with zero failed cells.
- **t96A03 accepted (codex-19, 2026-12-12).** 21 explicit semantic rows cover 17
  declarations and 86 authoritative printer sites; three red scholia match three ledger entries.
  The page separates both generated-relation directions, quotient descent and uniqueness, and the
  transported-homology setup and four goal clauses. It imports warning-free, is present in
  `completed-449.txt` and absent from the 19 exclusions, has no control characters or nonmonotone
  ranges, reports `COVERAGE OK`, and builds 127,428-byte HTML with zero failed cells.
- **b90A03 accepted (codex-19, 2026-12-12).** 11 explicit semantic rows cover five
  declarations and 116 authoritative printer sites; six red scholia match six ledger entries,
  alongside one violet encoding scholion correcting “L/L is Galois” to “L/K is Galois.” The page
  retains both properness contradictions, forward Sylow normality, reverse uniqueness, and every
  closer. It imports warning-free, is present in `completed-449.txt` and absent from the 19
  exclusions, has no control characters or nonmonotone ranges, reports `COVERAGE OK`, and builds
  177,780-byte HTML with zero failed cells.
- **a98A06 accepted (codex-19, 2026-12-12).** Six explicit semantic rows cover one
  declaration and 45 authoritative printer sites; two red scholia match two ledger entries,
  alongside one violet encoding scholion for the ambient-function representation of a
  punctured-domain function. Personal review corrected the analytic/global-differentiability row
  boundary before every gate was rerun. The page imports warning-free, is present in
  `completed-449.txt` and absent from the 19 exclusions, has no control characters or nonmonotone
  ranges, reports `COVERAGE OK`, and builds 63,946-byte HTML with zero failed cells.
- **m97A06 accepted (codex-19, 2026-12-12).** 36 explicit semantic rows cover 17
  declarations and 541 authoritative printer sites; 32 red scholia match 32 ledger entries. The
  236-site, 222-site, and 83-site fragments were independently checked, preserved unchanged, and
  assembled with cross-boundary review; deferred potential-derivative sites remain in one coherent
  two-derivative block. The page imports warning-free, is present in `completed-449.txt` and absent
  from the 19 exclusions, has no control characters or nonmonotone ranges, reports `COVERAGE OK`,
  and builds 1,061,808-byte HTML with zero failed cells.
- **t94J03 accepted (codex-19, 2026-12-12).** Three explicit semantic rows cover one
  declaration and 34 authoritative printer sites; the page and ledger contain no red defects.
  Personal review caught a deferred Euclidean-extension closer and corrected the site slices to
  0–10, 11–26, and 27–33 before every gate was rerun. The page imports warning-free, is present in
  `completed-449.txt` and absent from the 19 exclusions, has no control characters or nonmonotone
  ranges, reports `COVERAGE OK`, and builds 46,641-byte HTML with zero failed cells.
- **t95J05 accepted (codex-19, 2026-12-12).** 19 explicit semantic rows cover 19
  declarations and 192 authoritative printer sites; 12 red scholia match 12 ledger entries. An
  initial build correctly rejected an out-of-range final endpoint; line 410 was corrected to the
  actual closer at line 409 before every gate was rerun. The page retains the radial cap integral,
  slicing calculation, coarea mass argument, sphere integral, and final projective-space theorem.
  It imports warning-free, is present in `completed-449.txt` and absent from the 19 exclusions, has
  no control characters or nonmonotone ranges, reports `COVERAGE OK`, and builds 389,650-byte HTML
  with zero failed cells.
- **t95J02 accepted (codex-19, 2026-12-12).** 36 explicit semantic rows cover 36
  declarations and 223 authoritative printer sites; 14 red scholia match 14 ledger entries. The
  complete rowcheck retains the 38-site homology-kernel argument, induced-map injectivity,
  cross-declaration ordering, and both theorem closers. The page imports warning-free, is present
  in `completed-449.txt` and absent from the 19 exclusions, has no control characters or
  nonmonotone ranges, reports `COVERAGE OK`, and builds 340,060-byte HTML with zero failed cells.
- **m99A02 accepted (codex-19, 2026-12-12).** 21 explicit semantic rows cover 21
  declarations and 464 authoritative printer sites; ten red scholia match ten ledger entries. The
  297-site and 167-site fragments were independently checked, preserved unchanged, and assembled
  with contiguous cross-boundary review; the latter includes the 128-site integration-by-parts
  proof. The page imports warning-free, is present in `completed-449.txt` and absent from the 19
  exclusions, has no control characters or nonmonotone ranges, reports `COVERAGE OK`, and builds
  816,262-byte HTML with zero failed cells.
- **t96J01 accepted (codex-19, 2026-12-12).** One explicit semantic row covers one
  declaration and 26 authoritative printer sites; the page and ledger contain no red defects. The
  row retains compactness transfer through the surjection, closedness of both images, Urysohn
  separation, subtype continuity, and both endpoint closers. The page imports warning-free, is
  present in `completed-449.txt` and absent from the 19 exclusions, has no control characters or
  nonmonotone ranges, reports `COVERAGE OK`, and builds 24,520-byte HTML with zero failed cells.
- **t96A02 accepted (codex-19, 2026-12-12).** Four explicit semantic rows cover four
  declarations and seven authoritative printer sites; the page and ledger contain no red defects.
  The rows state the rational-homology Lefschetz number, finite wedge triangulation, fixed-point
  consequence, and final theorem assembly. The page imports warning-free, is present in
  `completed-449.txt` and absent from the 19 exclusions, has no control characters or nonmonotone
  ranges, reports `COVERAGE OK`, and builds 23,131-byte HTML with zero failed cells.
- **b01A02 accepted (codex-19, 2026-12-12).** Seven explicit semantic rows cover seven
  declarations and 192 authoritative printer sites; nine red scholia match nine ledger entries.
  The page retains Sylow counts at orders 85 and 255, Burnside transfer, the normal complement,
  triviality of the conjugation action, cyclicity, and every closer. It imports warning-free, is
  present in `completed-449.txt` and absent from the 19 exclusions, has no control characters or
  nonmonotone ranges, reports `COVERAGE OK`, and builds 279,209-byte HTML with zero failed cells.
- **t02A02 accepted (codex-19, 2026-12-12).** Eleven explicit semantic rows cover eleven
  declarations and 148 authoritative printer sites; the page and ledger contain no red defects.
  The rows retain quotient-relation equivalence, inverse-pair cancellation, cut-and-paste,
  square-to-two-crosscap identification, compact-to-Hausdorff promotion, and every closer. The
  page imports warning-free, is present in `completed-449.txt` and absent from the 19 exclusions,
  has no control characters or nonmonotone ranges, reports `COVERAGE OK`, and builds 212,636-byte
  HTML with zero failed cells.
- **t99J04 accepted (codex-19, 2026-12-12).** Nine explicit semantic rows cover nine
  declarations and 273 authoritative printer sites; five red scholia match five ledger entries.
  The rows retain dual-coordinate bijectivity, local and manifold inverse-function bridges,
  coordinate-map smoothness and derivative bijectivity, compact-source surjectivity, and every
  closer. The page imports warning-free, is present in `completed-449.txt` and absent from the 19
  exclusions, has no control characters or nonmonotone ranges, reports `COVERAGE OK`, and leaves
  a 361,585-byte HTML artifact with zero failed cells and zero missing cells.
- **t01A04 accepted (codex-19, 2026-12-12).** 178 explicit semantic rows cover 178
  declarations and 2,227 authoritative printer sites; 161 red scholia match 161 ledger entries.
  Nine independently checked fragments were preserved unchanged and assembled with source-ordered
  review across all eight boundaries. The rows retain the circle- and torus-cover constructions,
  quotient-respect and continuity arguments, neighbourhood homeomorphisms, parity-kernel range
  calculation, wedge pieces, and every closer. The page imports warning-free, is present in
  `completed-449.txt` and absent from the 19 exclusions, has no control characters or nonmonotone
  ranges, reports `COVERAGE OK`, and leaves a 3,692,874-byte HTML artifact with zero failed or
  missing cells.
- **t95A03 accepted (codex-19, 2026-12-12).** One explicit semantic row covers one
  declaration and six authoritative printer sites; the page and ledger contain no red defects.
  The row combines total boundedness of the whole space with completeness and applies the
  pseudometric compactness criterion, including the compact-space closer. The page imports
  warning-free, is present in `completed-449.txt` and absent from the 19 exclusions, has no
  control characters or nonmonotone ranges, reports `COVERAGE OK`, and leaves an 8,728-byte HTML
  artifact with zero failed or missing cells.
- **m02J03 accepted (codex-19, 2026-12-12).** Nineteen explicit semantic rows cover
  nineteen declarations and 338 authoritative printer sites; nine red scholia match nine ledger
  entries. Two independently checked fragments were preserved unchanged and assembled with
  source-ordered boundary review. The rows retain norm convergence, finite convex approximation,
  support bounds, schedule convergence, strict-coefficient convergence, the collected theorem,
  and every closer. The page imports warning-free, is present in `completed-449.txt` and absent
  from the 19 exclusions, has no control characters or nonmonotone ranges, reports `COVERAGE OK`,
  and leaves a 515,612-byte HTML artifact with zero failed or missing cells.
- **t94A03 accepted (codex-19, 2026-12-12).** Seven explicit semantic rows cover three
  declarations and 37 authoritative printer sites; one red scholium matches one ledger entry. The
  rows retain closedness of a Cantor copy, total disconnectedness, the interior-interval
  contradiction, and the Baire-category obstruction. The page imports warning-free, is present
  in `completed-449.txt` and absent from the 19 exclusions, has no control characters or
  nonmonotone ranges, reports `COVERAGE OK`, and leaves a 39,028-byte HTML artifact with zero
  failed or missing cells.
- **b00J02 accepted (codex-19, 2026-12-12).** Twelve explicit semantic rows cover seven
  declarations and 36 authoritative printer sites; four red scholia match four ledger entries.
  The rows retain the residue-field general-linear-group count, unit and determinant lifting,
  congruence-kernel identification and counting, canonical matrix lifts, reduction surjectivity,
  and the kernel-times-image closer. The page imports warning-free, is present in
  `completed-449.txt` and absent from the 19 exclusions, has no control characters or nonmonotone
  ranges, reports `COVERAGE OK`, and leaves a 68,258-byte HTML artifact with zero failed or
  missing cells.
- **b97A03 accepted (codex-19, 2026-12-12).** Eighty-two explicit semantic rows cover 62
  declarations and 737 authoritative printer sites; 37 red scholia match 37 ledger entries, with
  two violet encoding scholia accounted separately. Three independently checked fragments were
  preserved unchanged and assembled with source-ordered review across both boundaries. The rows
  retain sixth-root and zeta identities, automorphism counting and surjectivity, cubic-root field
  membership, order-two subgroup injectivity, the alternating-subgroup characterization, and
  every closer. The page imports warning-free, is present in `completed-449.txt` and absent from
  the 19 exclusions, has no control characters or nonmonotone ranges, reports `COVERAGE OK`, and
  leaves a 1,144,217-byte HTML artifact with zero failed or missing cells.
- **a03J07 accepted (codex-19, 2026-12-12).** Seven explicit semantic rows cover one
  declaration and 33 authoritative printer sites; three red scholia match three ledger entries,
  with one violet encoding scholium accounted separately. The rows retain rotation to the upper
  half-plane, analytic and growth-bound transfer, subquadratic growth, both boundary-ray bounds,
  and the Phragmén–Lindelöf closer. The page imports warning-free, is present in
  `completed-449.txt` and absent from the 19 exclusions, has no control characters or nonmonotone
  ranges, reports `COVERAGE OK`, and leaves a 64,529-byte HTML artifact with zero failed or
  missing cells.
- **a95J02 accepted (codex-19, 2026-12-12).** Sixteen explicit semantic rows cover four
  declarations and 143 authoritative printer sites; four red scholia match four ledger entries,
  with one violet encoding scholium accounted separately. The rows retain zero-set reduction,
  reciprocal decay and Liouville contradiction, the removable quotient, analytic order and local
  factor, the two exponent inequalities, bounded quotient, and monomial recovery. The page imports
  warning-free, is present in `completed-449.txt` and absent from the 19 exclusions, has no control
  characters or nonmonotone ranges, reports `COVERAGE OK`, and leaves a 194,997-byte HTML artifact
  with zero failed or missing cells.
- **a00J01 accepted (codex-19, 2026-12-12).** Eleven explicit semantic rows cover four
  declarations and 67 authoritative printer sites; four red scholia match four ledger entries,
  with one violet encoding scholium accounted separately. The rows retain the probability-space
  upper bound, reciprocal-power convergence, positive finite-measure level sets, the large-exponent
  lower bound, monotonicity, and both halves of the order-limit argument. The page imports
  warning-free, is present in `completed-449.txt` and absent from the 19 exclusions, has no control
  characters or nonmonotone ranges, reports `COVERAGE OK`, and leaves a 120,918-byte HTML artifact
  with zero failed or missing cells.
- **b94A02 accepted (codex-19, 2026-12-12).** Seventeen explicit semantic rows cover six
  declarations and 137 authoritative printer sites; nine red scholia match nine ledger entries,
  with one violet encoding scholium accounted separately. The rows retain the coefficient map,
  balanced multiplication and tensor descent, surjectivity and pure-tensor formulas, inverse
  construction, quotient generator, and the nonzero-kernel contradiction. The page imports
  warning-free, is present in `completed-449.txt` and absent from the 19 exclusions, has no control
  characters or nonmonotone ranges, reports `COVERAGE OK`, and leaves a 171,528-byte HTML artifact
  with zero failed or missing cells.

- **a94A06 blocked by pinned-input inventory conflict (codex-19, 2026-12-12).** The sole
  canonical render exited cleanly with 57 declarations and 364 sites, but those records describe
  the contour-integration declaration family while the pinned `Main.lean` contains the
  real-variable antiderivative family; only `integral_x7_over_1_plus_x12` intersects. The complete
  record has zero `error` and zero `proof_error`, but its sites cannot truthfully align to the
  pinned source. Evidence is preserved under the standard record path and `a94A06-run.md`; no
  semantic rows, page, ledger, or HTML were created, and no rerender or workaround was attempted.
- **a94A06 inventory cause repaired on the advanced pin (codex-21, 2026-12-12).** The cause
  was a stale `.olean` and typed surface: `statement_dump` trusted their declaration ranges over
  the exact source root. `mfuton-share` commit `2f0c95af3` adds a global typed/source theorem-
  inventory preflight and regression. After rebuilding at source pin `736c6f3f19`, the natural
  render contains exactly the ten pinned declarations, 147 authoritative `steps["sites"]`
  entries, and no errors; the old contour
  declarations are absent. The repaired record is stored with the advanced pin in its filename.
  The checker commit is integrated on `pilot/p3-good`; the repaired page is not silently mixed
  into the frozen `ea428664a` acceptance set.
- **a94A06 accepted after inventory repair (codex-19, 2026-12-12).** Seventeen explicit
  semantic rows cover ten exact declarations and all 147 authoritative `steps["sites"]` entries;
  twelve red scholia match twelve ledger entries and there are no encoding scholia. The repaired
  and original mismatched records remain preserved. `Main.lean` is byte-identical at the frozen
  and advanced Lean pins (SHA-256 `32de39b00ff00388d063a3239b2f05821f827ce23f5008e209d14599e2816450`),
  and the run record names printer `ea428664a`, guards through `062610598`, and both source pins.
  Exact inventory, both error fields, warning-free import, coverage, text, ordering, personal
  closer review, snapshot identity, source equivalence, and artifact audits pass. Standard HTML
  is 312,557 bytes with zero failed or missing cells.
- **t00A02 blocked by shared declaration-resolver conflict (codex-19, 2026-12-12).** The sole
  canonical render and pinned-module comparison are clean: 17 declarations, 160 sites, zero
  `error`, zero `proof_error`, and no inventory mismatch. Qualified names make `covcheck.py` pass,
  but `rowcheck.py` and `build_aligned.py` index only terminal components and reject
  `apm_t00A02_coverWitness.regular`; terminal names are invalid because `covcheck.py` then aliases
  `regular` with `not_regular` and reports duplicate coverage. The blocked draft, ledger, record,
  and run evidence are preserved; no checker was weakened, and no HTML or acceptance claim exists.
- **t00A02 resolver cause repaired on the pilot lineage (codex-21, 2026-12-12).** Commit
  `5a8aa3d38` introduces one declaration resolver for coverage, row inspection, and building:
  exact qualified names win, unique component-boundary suffixes remain compatible, and ambiguous
  suffixes fail explicitly. Focused `regular`/`not_regular` and ambiguous-terminal regressions pass.
  Against the preserved record, coverage and the 183-line rowcheck pass and a resolver-validation
  HTML build has zero failed or missing cells. The resolver and `a02J03` collision extension are
  integrated consecutively on `pilot/p3-good`; a standard-path final artifact audit remains before
  `t00A02` can move from blocked evidence to page acceptance.
- **t00A02 accepted after resolver repair (codex-19, 2026-12-12).** Twenty-three explicit
  semantic rows cover 17 declarations and 160 authoritative printer sites; eight red scholia match
  eight ledger entries, with one violet encoding scholium accounted separately. The preserved
  record was not rerendered and the reviewed mathematical prose was unchanged. Exact qualified
  `regular` and `not_regular` identities pass the integrated resolver, full coverage and ordering,
  and personal review of every closer. The page imports warning-free, has no control characters or
  nonmonotone ranges, reports `COVERAGE OK`, and leaves a standard 191,731-byte HTML artifact with
  zero failed or missing cells.
- **m98A02 accepted (codex-19, 2026-12-12).** Nine explicit semantic rows cover one
  declaration and 45 authoritative printer sites; four red scholia match four ledger entries,
  with one violet encoding scholium accounted separately. The rendered declaration inventory
  exactly matches the pinned module. The rows retain norm-bound/continuity equivalence,
  completeness of the operator space, the Neumann inverse and both inverse identities, and the
  lower and geometric-series upper norm bounds. The page imports warning-free, is present in
  `completed-449.txt` and absent from the 19 exclusions, has no control characters or nonmonotone
  ranges, reports `COVERAGE OK`, and leaves a 79,666-byte HTML artifact with zero failed or
  missing cells.
- **a02J03 blocked by the shared declaration-resolver conflict (codex-19, 2026-12-12).** The
  sole canonical render is otherwise clean and inventory-correct: 30 declarations, 907 sites,
  zero `error`, zero `proof_error`, and no source mismatch. Its exact inventory contains
  `setIntegral_comp_smul_Icc` and `tendsto_setIntegral_comp_smul_Icc`; suffix coverage conflates
  them, while the other shared tools reject qualified identities. The record and conflict log are
  preserved. No fragment was authored, although indices 0–9 would form a 298-site prefix, because
  the eventual page could not pass coherent resolver gates; no HTML or acceptance claim exists.
- **The shared declaration resolver now clears both collision families on the pilot lineage
  (codex-21, 2026-12-12).** Commits `5a8aa3d38` and `74f083670` give coverage, row inspection,
  and building one identity contract and add real-shape regressions for qualified
  `regular`/`not_regular`, the `setIntegral_comp_smul_Icc` suffix collision, and genuinely
  ambiguous terminal names. All three tests pass. Against both preserved records, coverage and
  complete rowchecks pass and resolver-validation HTML has zero failed or missing cells. Both
  commits are integrated on `pilot/p3-good`; formal acceptance remains deferred until standard-
  path final artifact audits replace the `.resolver.html` validation artifacts.
- **a02J03 accepted after resolver repair (codex-19, 2026-12-12).** Fifty-six explicit
  semantic rows cover 30 declarations and 907 authoritative printer sites; 31 red scholia match
  31 ledger entries. Four checked fragments were preserved unchanged and assembled using the
  integrated exact resolver, which keeps `setIntegral_comp_smul_Icc` distinct from
  `tendsto_setIntegral_comp_smul_Icc`. Full source-ordered boundary and closer review passes. The
  page imports warning-free, has no control characters or nonmonotone ranges, reports `COVERAGE
  OK`, and leaves a standard 1,300,440-byte HTML artifact with zero failed or missing cells.
- **a02J03 annotations repaired after reader spot-check (codex-18, 2026-12-12).** A complete
  visible-gap audit found 37 gap-bearing printer steps. Fourteen previously sat in rows without a
  scholium; they reduce to ten distinct missing mathematical explanations after documented
  consolidation. The page now has 41 red scholia matching 41 ledger entries, and every visible gap
  has a Lean-local mathematical annotation; none is intentionally unannotated. The
  `indicator_bound` note explicitly supplies `k⁻¹(kb-ka)=b-a` and the resulting denominator.
  Review also corrected three printer-step row boundaries while leaving the informal prose and
  authoritative 907-site record unchanged. Coverage, import, row, text, monotonicity, TeX, and
  HTML gates pass. The rebuilt spot-check copy is publicly byte-identical (SHA-256
  `4bf29095a8f73e542632eb6ed2619572825b69053ae5ee995e90b8356984606c`), returns HTTP 200, and has
  zero failed or missing-cell markers.
- **a97J07 blocked by rendered-source inventory failure (codex-19, 2026-12-12).** The pinned
  `Main.lean` contains theorem `apm_a97j07`, but the sole canonical render emitted only a
  module-level record with zero sites, `error="SourceInventoryMismatch"`, and no proof declaration.
  The error record and run evidence are preserved. No rerender, semantic authoring, page, ledger,
  coverage claim, HTML, timeout change, workaround, or acceptance occurred.
- **a97J07 inventory parser repaired on the pilot lineage (codex-21, 2026-12-12).** The source,
  `.olean`, and typed surface were correct; the independent inventory parser lost the final
  declaration when indented comment-only lines followed its proof. Commit `062610598` removes
  Lean comments with the existing nested-comment/string-aware scanner before structural command
  boundary analysis. Focused real-corpus recovery and stale-inventory rejection tests pass. The
  natural canonical render now exposes exactly `apm_a97j07`, 100 authoritative `steps["sites"]`
  entries, and no errors. (The initial repair report's count of nine was incorrect.) Its repaired
  record is stored with the repair commit in its filename; the commit is integrated on
  `pilot/p3-good`, and formal page acceptance awaits a standard-path artifact audit.
- **a97J07 accepted after inventory-parser repair (codex-19, 2026-12-12).** Twelve explicit
  semantic rows cover the exact theorem `apm_a97j07` and all 100 authoritative sites; the page and
  ledger contain no red or encoding scholia. The original mismatch record remains preserved, and
  provenance names printer `ea428664a` plus guards through `062610598`. Every row and the line-142
  closer were reviewed against pinned `Main.lean`. The page imports warning-free, reports
  `COVERAGE OK`, has no controls, tabs, or nonmonotone ranges, and leaves a standard 218,147-byte
  HTML artifact with zero failed or missing cells.
- **t91J06 accepted (codex-19, 2026-12-12).** Thirty-seven explicit semantic rows cover 18
  declarations and 723 authoritative printer sites; 21 red scholia match 21 ledger entries. Three
  independently checked fragments were preserved unchanged and assembled with exact pinned
  declaration identity and source-ordered review across both boundaries. The rows retain ramp
  extensions, coordinate pieces and seams, continuity and strict increase, range and endpoint
  identities, orientation cases, stage independence, embedding equivalence, openness, and the
  final homeomorphism closer. The page imports warning-free, is present in `completed-449.txt` and
  absent from the 19 exclusions, has no control characters or nonmonotone ranges, reports
  `COVERAGE OK`, and leaves a 775,170-byte HTML artifact with zero failed or missing cells.
- **m02A05 blocked at renderer startup pending pipeline diagnosis (codex-20, 2026-12-12).**
  Selection is valid at zero-based manifest index 93, absent from the 19 exclusions, with no prior
  staging artifact; its `Main.lean` blob is identical at the frozen and advanced source pins. The
  sole attempted `statement_dump` invocation exited before record creation while importing
  `Lean.Level` under `/usr/bin/python3`. No declaration inventory, site count, semantic rows, or
  acceptance claim exists. The traceback is preserved under `logs/m02A05-062610598.log`; a
  canonical-environment comparison and structural diagnosis are required before any render retry.
- **m02A05 startup cause resolved; canonical render clean (codex-20, 2026-12-12).** The failed
  dispatch used `/usr/bin/python3` 3.12.3, which evaluated a `Lean.Level` type annotation during a
  circular import. The pilot launcher and successful prior runs use
  `/home/joe/.venvs/mfuton314/bin/python` 3.14.7, where annotation evaluation is deferred. This is
  an invocation error, not a printer or page defect; no source change or special case was needed.
  One canonical recovery render under the established 3.14 environment ended naturally with 49
  exact declarations, 611 authoritative `steps["sites"]` entries, and zero `error` or
  `proof_error`. The failed log, diagnosis, exact recovery script, record, and audit are preserved.
  The first declaration-complete semantic batch is planned as 24 declarations and 279 sites; the
  remaining 25 declarations contain 332 sites.
- **m02A05 semantic authoring stopped on a printer correctness conflict (codex-20,
  2026-12-12).** In `apm_m02a05_hyperbolic_solution_form`, pinned Lean line 410 obtains
  `u(t) / sinh(t) = C`, and line 411 uses that equality with `sinh(t) != 0` to conclude
  `u(t) = C * sinh(t)`. Authoritative site 21 instead prints `sinh(t) / t = C`, changing both
  operands and invalidating the printed transition. The exact-identity join and complete record
  audit still report 49 declarations, 611 sites, and zero error fields, so those gates alone do
  not detect this semantic corruption. The source lines, rendered bytes, record hashes, and
  conflict receipt are preserved. No batch, rerender, or acceptance claim was made; a general
  printer regression and structural repair are required before authoring resumes.
- **m02A05 pointwise-division printer repaired (codex-20, 2026-12-12).** In a function quotient
  applied to `t`, the application dispatcher passed the complete spine to a fraction rule whose
  last-two-visible-arguments heuristic selected `sinh` and `t`, dropping `u`. Commit `c97d828166`
  reads the quotient's declared operand positions and distributes a trailing application only when
  the typed instance identifies pointwise division (`instHDiv` over `Pi.instDiv`). A real-corpus
  regression that fails before the fix passes afterward; the focused regression, core printer
  suite, and paper-rule compilation suite pass 42 tests. A broader comparison was interrupted after
  parent and child reproduced the same six failures, so it is not claimed as passing. One canonical
  Python 3.14 render contains 49 exact declarations, 611 sites, and no error fields; the disputed
  site now prints `u(t) / sinh(t) = C`, its closer matches Lean, and two analogous witness equations
  change for the same structural reason. Old and corrected records remain preserved. Integration
  into the maintained pilot lineage and semantic batching remain before page acceptance.
- **m02A05 pointwise-division fix integrated and WIP batch 00 checked (codex-20,
  2026-12-12).** Maintained `pilot/p3-good` fast-forwarded cleanly to `c97d828166`; the focused
  regression, printer, and rule-compilation suites pass all 42 tests there. The broader comparison
  retains the same six failures on parent and child and is not claimed as passing. A permanent
  declaration-complete fragment covers the first 24 source-order declarations through
  `apm_m02a05_trig_solution_form`: 87 mathematical rows cover all 279 authoritative sites and all
  43 closers exactly once. Corrected hyperbolic and trigonometric quotient witnesses and their
  downstream equalities were checked directly against the record and pinned Lean. All fragment
  gates pass; 26 red scholia match 26 ledger entries. This is WIP, not page acceptance; 25
  declarations and 332 sites remain.
- **m02A05 WIP batch 01 checked with visible-gap accounting (codex-20, 2026-12-12).** The
  second permanent fragment covers 22 source-order declarations through
  `apm_m02a05_zero_right_energy_bound`: 75 mathematical rows cover 292 authoritative sites and 44
  closers exactly once. Each of 13 visible gap occurrences has a mathematically specific red
  scholium; a fourteenth note records an implicit right-endpoint substitution, and all 14 match the
  fragment ledger. Complete identity/error audit, coverage, import, text, monotonicity, TeX,
  corrected-quotient, and personal Lean-route checks pass. Batch 00 and all render/conflict
  evidence remain unchanged. This is WIP, not page acceptance; three declarations and 40 sites
  remain.
- **m02A05 final WIP batch 02 checked (codex-20, 2026-12-12).** The final fragment covers
  `apm_m02a05_wirtinger_sharp`, `apm_m02a05_wirtinger`, and `apm_m02a05`: 16 mathematical rows
  cover all 40 authoritative sites and four closers exactly once. Its sole visible gap is annotated
  with the missing interval-integrability reason, and all three red scholia match the fragment
  ledger. Full identity/error, coverage, import, text, monotonicity, TeX, corrected-quotient,
  Lean-route, and preservation checks pass. Across batches 00–02 all 49 declarations and 611 sites
  are accounted for. The fragments remain WIP until full-page assembly and cross-boundary review.
- **m02A05 accepted after pointwise-division repair (codex-20, 2026-12-12).** The assembled
  source-ordered page has 178 mathematical rows covering 49 declarations, 611 authoritative sites,
  and 91 closers exactly once. It contains 44 red scholia and one encoding scholium. All 43 visible
  gap occurrences are accounted for: 42 have row-local annotations and one duplicate
  nonzero-denominator fact is explicitly receipted. Cross-boundary Lean review added a local
  explanation for splitting the oscillatory integral. Both corrected quotient formulas are present
  in the record and HTML. Full identity/error, coverage, import, text, order, TeX, annotation,
  provenance, preservation, and artifact gates pass; standard HTML is 1,171,916 UTF-8 bytes with
  zero failed or missing cells. Its public spot-check copy is byte-identical (SHA-256
  `bbf7f644b908d9261f0311cc17ae45cf60fa0d1a6d48b3b0a29146faabe4185f`) and returns HTTP 200.
- **a02J05 accepted (codex-20, 2026-12-12).** One semantic row covers the sole declaration,
  authoritative site, and closer: a direct application of
  `ConstructionTargets.Sinc.dirichlet_integral_improper`. Exact inventory and both error fields are
  clean. There are no visible gaps or red defects. Three non-red scholia separately identify the
  symmetric-limit encoding, the imported theorem's damping argument, and the harvested contour
  proof's divergent route. Full coverage, import, text, order, TeX, annotation, provenance, HTML,
  and artifact gates pass; standard HTML is 9,669 bytes with zero failed or missing cells.
- **t98A03 first render lost with execution transport (codex-19/codex-17 audit,
  2026-12-12).** Selection is valid at zero-based manifest index 94. The sole attempted renderer's
  execution transport was replaced and its session handle lost. Later read-only audit found no
  surviving `statement_dump` process and a zero-byte, zero-record standard output file (empty-file
  SHA-256 `e3b0c442...`). It therefore contains no authoritative statement, error, or coverage
  evidence. The empty artifact is preserved under an explicit transport-loss name before one
  fresh canonical render is permitted; no partial authoring or acceptance claim is valid.
- **t98A03 recovery render stopped at source-inventory preflight (codex-19, 2026-12-12).** The
  permitted fresh Python 3.14 render at maintained printer head `9d11753ee` ended naturally in
  9.629 seconds, but emitted one module-level `SourceInventoryMismatch` record, zero proof
  declarations, and zero authoritative sites against pinned `Main.lean` containing 168 declaration
  tokens from `apm_t98a03_X` through `apm_t98a03`. The mismatch record (SHA-256
  `1abb3487...32441`) and the zero-byte transport-loss record remain distinct and preserved. No
  semantic source, fragment, ledger, HTML, retry, timeout change, or acceptance claim was made. A
  general inventory/parser diagnosis is required before any further canonical render.
- **t98A03 anonymous-instance inventory repaired and clean record rendered (codex-19,
  2026-12-12).** Five anonymous `instance : ...` commands compile to theorem-kind constants with
  synthesized `inst...` names and declaration ranges, but they are not author-named reader
  theorems. Commit `6b351b2ff` records anonymous-instance command starts in the source CST and
  excludes a compiled constant only when its exact range begins at such a command; named instances
  and authored theorem/lemma commands retain exact source/range comparison. The real-corpus
  regression and full statement-dump tests pass. One post-repair Python 3.14 render ended naturally
  with 121 exact declarations, 3,060 authoritative sites, `error=0`, and `proof_error=0`; record
  SHA-256 is `ca6a3abe...1ce17`. The zero-byte transport-loss record and pre-repair mismatch record
  remain preserved. Semantic authoring has not yet begun and must proceed in declaration-complete
  batches no larger than 300 sites.
- **t98A03 permanent WIP batch 00 checked (codex-19, 2026-12-12).** The largest source-order
  prefix within the ceiling covers source indices 0–9 (compiler-record indices
  `112,63,40,16,76,113,98,69,90,26`): ten declarations, 23 semantic rows, and 283 authoritative
  sites. Adding the next 30-site declaration would exceed 300. Full 121-identity/3,060-site record
  audit, exact local coverage, every closer, warning-free import, controls/tabs, source/range/site
  monotonicity, TeX, compilation, personal `Main.lean` review, and artifact gates pass. All 12
  visible markers have distinct row-local mathematical red scholia, with no generic or unaccounted
  receipts. The three historical/clean records retain their hashes. This is WIP, not page
  acceptance; source indices 10–120 remain: 111 declarations and 2,777 sites.
- **t98A03 permanent WIP batch 01 checked (codex-19, 2026-12-12).** Source indices 10–16 map to
  compiler-record indices `95,58,8,4,116,54,1` and cover seven declarations, 23 semantic rows, and
  251 authoritative sites. Adding source index 17's 56 sites would exceed the 300-site ceiling.
  Full-record audit, exact local coverage, every closer, warning-free import, controls/tabs,
  source/range/site monotonicity, TeX, compilation, rowcheck, preservation, and final artifact
  gates pass. All 11 visible markers have specific row-local red scholia, with no generic or
  unaccounted receipts. Batch 00 and all three render records retain their hashes. This is WIP, not
  page acceptance; source indices 17–120 remain: 104 declarations and 2,526 sites.
- **t98A03 permanent WIP batch 02 checked (codex-19, 2026-12-12).** Source indices 17–19 map to
  compiler-record indices `3,73,21` and cover three declarations, 18 semantic rows, and 234
  authoritative sites. Adding source index 20's 82 sites would exceed the ceiling. Full-record
  audit, exact local coverage, every closer, warning-free import, controls/tabs, source/range/site
  monotonicity, TeX, compilation, rowcheck, preservation, and final artifact gates pass. All three
  visible markers have specific row-local red scholia, with no generic or unaccounted receipts.
  Batches 00–01 and all three records retain their hashes. This is WIP, not page acceptance; source
  indices 20–120 remain: 101 declarations and 2,292 sites.
- **t98A03 permanent WIP batch 03 checked (codex-19, 2026-12-12).** Source indices 20–56 map to
  37 exact compiler records and cover 37 declarations, 44 semantic rows, and 299 authoritative
  sites; adding source index 57's six sites would exceed the ceiling. Full-record audit, exact local
  coverage, every closer, warning-free Python 3.14 import under `-W error`, controls/tabs,
  source/range/site monotonicity, TeX, compilation, rowcheck, preservation, and artifact gates pass.
  All 16 visible markers have specific row-local red scholia, with no generic or unaccounted
  receipts. Batches 00–02 and all three records retain their hashes. This is WIP, not page
  acceptance; source indices 57–120 remain: 64 declarations and 1,993 sites.
- **t98A03 permanent WIP batch 04 checked (codex-19, 2026-12-12).** Source indices 57–60 map to
  compiler-record indices `72,22,93,46` and cover four declarations, 12 semantic rows, and 171
  authoritative sites. Source index 61 has 210 sites and would bring the batch to 381. Full-record
  audit, exact local coverage, every closer, warning-free Python 3.14 import under `-W error`,
  controls/tabs, source/range/site monotonicity, TeX, compilation, rowcheck, preservation, and
  artifact gates pass. Both visible markers have specific row-local red scholia, with no generic or
  unaccounted receipts. Batches 00–03 and all records retain their hashes. This is WIP, not page
  acceptance; source indices 61–120 remain: 60 declarations and 1,822 sites.
- **t98A03 permanent WIP batch 05 checked (codex-19, 2026-12-12).** Source indices 61–64 map to
  compiler-record indices `111,18,28,67` and cover four declarations, 20 semantic rows, and 288
  authoritative sites. The 210-site Hausdorff proof is divided into 13 genuine source-local
  mathematical transitions; every closer is retained. Adding source index 65's 28 sites would
  exceed the ceiling. Full-record audit, exact local coverage, warning-free import under `-W error`,
  controls/tabs, source/range/site monotonicity, TeX, compilation, rowcheck, preservation, and
  artifact gates pass. All eight visible markers have specific row-local red scholia. Batches
  00–04 and all records retain their hashes. This is WIP, not page acceptance; source indices
  65–120 remain: 56 declarations and 1,534 sites.
- **t98A03 permanent WIP batch 06 checked (codex-19, 2026-12-12).** Source indices 65–70 map to
  compiler-record indices `45,83,92,34,105,55` and cover six declarations, 18 semantic rows, and
  244 authoritative sites. Adding source index 71's 96 sites would exceed the ceiling. Full-record
  audit, exact local coverage, every closer, warning-free import under `-W error`, controls/tabs,
  source/range/site monotonicity, TeX, compilation, rowcheck, preservation, and artifact gates pass.
  All seven visible markers have specific row-local red scholia. Batches 00–05 and all records
  retain their hashes. This is WIP, not page acceptance; source indices 71–120 remain: 50
  declarations and 1,290 sites.
- **t98A03 permanent WIP batch 07 checked (codex-19, 2026-12-12).** Source index 71 maps to
  compiler-record index 57 and covers one declaration, five semantic rows, and 96 authoritative
  sites. Source index 72 has 260 sites and would exceed the ceiling if included. Full-record audit,
  exact local coverage, closer review, warning-free import under `-W error`, controls/tabs,
  source/range/site monotonicity, TeX, compilation, rowcheck, preservation, and artifact gates pass.
  Its sole visible marker has one specific row-local red scholium. Batches 00–06 and all records
  retain their hashes. This is WIP, not page acceptance; source indices 72–120 remain: 49
  declarations and 1,194 sites.
- **t98A03 batch 08 authored; final preservation audit pending (codex-19, 2026-12-12).** Source
  indices 72–73 map to compiler records `97,48` and cover two declarations, ten rows, and 275 sites.
  The 260-site proof is split into nine genuine source-local transitions, followed by the 15-site
  local-homeomorphism declaration. Full-record audit, exact local coverage, import, rowcheck,
  compilation, and 4/4 specific marker-to-red accounting pass. However, the execution window ended
  before appending the batch to `t98A03-run.md` and rerunning the comprehensive preservation-hash
  and final-artifact audit. Therefore batch 08 is not yet treated as a frozen permanent fragment,
  and batch 09 must not begin until those gates close. If preserved, source indices 74–120 would
  remain: 47 declarations and 919 sites.
- **t98A03 batch 08 preservation closed and permanent (codex-19, 2026-12-12).** The deferred
  comprehensive audit reproduces every batch 00–07 and transport-loss/mismatch/clean record hash,
  and independently passes the 121-declaration/3,060-site record audit, exact 275/275 coverage,
  warning-free import under `-W error`, controls/tabs, monotonicity, TeX, compilation, rowcheck,
  every closer, and 4/4 marker-red mapping. The run record now contains exact provenance and hashes.
  Batch 08 is therefore a permanent WIP fragment; its source hash remains `a8a7cedd...a8b84`.
- **t98A03 permanent WIP batch 09 checked (codex-19, 2026-12-12).** Source indices 74–78 map to
  compiler indices `35,89,104,51,96` and cover five declarations, 15 semantic rows, and 283 sites.
  Adding source index 79's 19 sites would exceed the ceiling. All fragment gates pass, including
  exact coverage, every closer, preservation, and 14/14 specific marker-to-red dispositions. Batch
  source SHA-256 is `0379b310...c7b5`. This is WIP, not page acceptance; source indices 79–120
  remain: 42 declarations and 636 sites.
- **t98A03 permanent WIP batch 10 checked (codex-19, 2026-12-12).** Source indices 79–98 map to
  20 exact compiler records and cover 20 declarations, 29 semantic rows, and 287 authoritative
  sites. Adding source index 99's 14 sites would exceed the ceiling. Full-record audit, exact
  287/287 local coverage, every closer, warning-free import under `-W error`, controls/tabs,
  source/range/site monotonicity, TeX, compilation, rowcheck, personal Lean review, preservation,
  and artifact gates pass. All 26 visible markers have specific row-local red scholia, including
  grounded repeated-emission dispositions. Batches 00–09 and all three records retain their hashes.
  Batch source SHA-256 is `2513a0b4...f321`. This is WIP, not page acceptance; source indices
  99–120 remain: 22 declarations and 349 sites.
- **a94J04 semantic authoring stopped on a typed-notation conflict (codex-20, 2026-12-12).**
  Selection is valid at zero-based manifest index 96. Its sole canonical render has 33 exact
  declarations, 443 authoritative sites, and zero error fields. In `apm_a94j04_real` sites 17 and
  21, Lean integrates functions of a real variable against Lebesgue measure whose values lie in
  `L²(R)`; the printer instead places `L²(R)` in the domain position of its `L¹` notation. The
  printed type therefore misstates the integral. The affected declaration lies in the largest
  eligible 17-declaration/295-site prefix, so no fragment was accepted. Record, source spans, and
  conflict receipt are preserved; a general typed-notation regression and structural repair are
  required before rerendering or semantic authoring.
- **a94J04 `Integrable` domain/value notation repaired and integrated (codex-20,
  2026-12-12).** The old rule passed the function's value type as its integration domain. Commit
  `9d11753eea` matches the full typed application, takes the domain from its declared domain
  argument, and prints the value type separately when needed. The real-corpus regression fails at
  the old head and passes at the integrated maintained head; all 43 focused tests pass. The broader
  suite has 2,052 passes and the same six failures on both heads. One canonical Python 3.14 render
  preserves all 33 declarations, 443 sites, and site counts with zero error fields. The disputed
  sites now put `R` in the domain and retain `L²(R)` as the value type; two related declarations
  receive the same structural correction. Original and corrected records plus the conflict receipt
  remain preserved. Semantic batching remains before page acceptance.
- **a94J04 batching stopped on a citation-scope conflict (codex-20, 2026-12-12).** In
  `poisson_translation_average_toLp`, site 70 cites fact (23) for integrability at a newly
  introduced `x`. Fact (23) belongs inside the preceding `hslice` proof and concerns that inner
  bound variable; Lean obtains the new integrability fact from the outer `hslice` result via
  `filter_upwards [hslice] with x hφx`. The printed citation therefore crosses a proof boundary and
  changes the argument's basis. Both records and conflict receipts remain preserved. The planned
  17-declaration/295-site fragment and 16-declaration/148-site suffix remain unauthored; a general
  citation-scope regression and structural repair are required before rerendering.
- **a94J04 scope investigation also found binder-location aliasing (codex-20,
  2026-12-12).** Four distinct binder introductions in `poisson_translation_average_toLp`
  (sites 24, 38, 63, and 69) all carry the first introduction's stored source range, although site
  69's actual sentence occurs much later. Site 70 itself points to the correct sentence and still
  contains the invalid inner-proof citation, so location aliasing does not explain away the scope
  defect. It does mean a scope regression keyed only to the corrupted site-69 range would test the
  wrong binder. Repair must therefore establish distinct occurrence/location identity first, then
  establish citation-scope identity on the corrected locations. No printer change or rerender was
  made at this stop; all evidence remains preserved.
- **a94J04 binder-location repair committed; scope repair stopped on owned orphan rewrite
  (codex-20, 2026-12-12).** Commit `d994ddcfd5` replaces `proof.find(sentence)` attribution with
  step identity carried through block ordering, giving the four repeated introductions four
  distinct correct ranges. An ownership-aware citation diagnostic also makes site 70 cite the
  completed `hslice` fact rather than its sibling's inner fact. However, that repair leaves the
  valid rewrite owned by `hslice` (`simpa [hxn] using hx n`, removing the indicator) in
  `orphan_rewrite_chains` instead of printing it at the close of its own proof. Eight focused tests
  pass, but the scope change is uncommitted and the maintained pilot head is unchanged. Ownership
  must prevent sibling leakage while still emitting the owned rewrite; partial integration or
  rewrite suppression is invalid.
- **a94J04 scope repair exposed an earlier `L²` coercion/rewrite conflict (codex-20,
  2026-12-12).** At sites 39 and 40, Lean uses `Lp.coeFn_smul` and `Lp.coeFn_sub` to move from
  operations on `L²` classes to pointwise operations on representatives, but the printer emits
  byte-identical left and right sides. The seven-row rewrite chain that uses those hypotheses to
  reach `phi(z,x)` is orphaned on both the maintained and diagnostic heads. Typed tracing also
  confirms the later `hslice` transport inputs (`hxn` and `hx n`), while its indicator-removal row
  remains orphaned and site 70 only becomes correct in diagnostic output. Binder-location commit
  `d994ddcfd` remains preserved; no second commit or integration occurred. Coercion visibility,
  owned-chain attachment, and sibling-safe citation must all hold before rerendering.
- **a94J04 representative equations repaired; a third owned closer is missing (codex-20,
  2026-12-12).** Commit `741f6944f9`, atop the binder-location fix, preserves representative
  coercions and recognizes pointwise `Function.hasSMul` and `Pi.instSub`; sites 39 and 40 now print
  nontrivial pointwise equations, with real-corpus regression coverage. Investigation then found
  that `hpoint` also ends with six owned rewrite rows—kernel distribution, integral splitting,
  convolution, and unit mass—which remain orphaned when the walker advances from site 72 to
  `hdiff`. Together with the seven-row `hGphi` chain and `hslice` indicator-removal row, this shows
  one general lifecycle failure: pending rewrite chains are not reliably attached at their owning
  proof's closer. The two commits remain unintegrated; no canonical rerender or semantic authoring
  occurred.
- **a94J04 owner-aware rewrite lifecycle repaired and integrated (codex-20, 2026-12-12).** Commits
  `d994ddcfd`, `741f6944f`, and ownership fix `39af65ff1` are integrated in order on the maintained
  `pilot/p3-good` lineage. The walker now resolves pending rewrite rows against their owning fact
  before leaving its proof block, preventing a sibling proof from claiming them by depth and
  displayed-goal coincidence. One canonical Python 3.14 render matches all 33 declarations and all
  443 authoritative sites with `error=0` and `proof_error=0`: `hGphi` ends in its seven-row
  pointwise chain, `hslice` retains the `hxn` indicator-removal row and site 70 cites completed fact
  (17), and `hpoint` retains all six integral/convolution/unit-mass closing rows before `hdiff`.
  Binder ranges, representative operations, and corrected `Integrable` notation also remain
  correct. Fifty-three focused/relevant tests pass; broader comparisons reproduce the same six
  failures on both heads. The corrected record is `f02f8a24...a47d`. Four other orphan chains remain
  in the audited declaration and require Lean-grounded classification before semantic authoring.
- **a94J04 orphan classification exposed three further mathematical omissions (codex-20,
  2026-12-12).** Lean-grounded review of the remaining chains found that site 25 proves only
  quasi-measure preservation of scaling, then the page skips composition with translation needed
  for the fiber map `z |-> x - y*z` before `hqmp`. The five-row `hG` chain is also necessary: kernel
  nonnegativity, the triangle inequality, and translation invariance establish the domination bound
  used at site 22. In `hkcont`, arithmetic contradiction plumbing may remain internal, but the page's
  quotient-continuity citation omits the nonvanishing denominator obligation Lean discharges. Two
  ownerless translation chains at `s=y*z` and `s=0` duplicate the already printed universal
  translation-invariance proof; their redundancy is mathematically established, but the pipeline
  still needs a principled suppression invariant and permanent regression. No rerender, semantic
  fragment, or marker accounting was accepted; all 33 declarations and 443 sites remain pending.
- **a94J04 continuity citation drops a typed `curry` operand (codex-20, 2026-12-12).** A
  single-declaration diagnostic at site 9 shows Lean applies `ContinuousMap.continuous` to
  `ContinuousMap.curry T`, yielding continuity of the family `s |-> (x |-> x-s)` into the
  continuous-map space. The printer's cited-data list retains only `T`, which instead states
  continuity on the product and does not establish the needed conclusion. The typed application,
  printed sites 7–9, and unchanged `39af65ff1` record are preserved. This is a separate semantic
  conflict; the prior `hqmp`, `hG`, `hkcont`, and duplicate-suppression repairs remain pending, and
  no new render or fragment is accepted.
- **a94J04 curried operand repaired; quotient obligation exposes `forallE` rendering defect
  (codex-20, 2026-12-12).** Commit `52d035d956` preserves the complete explicit theorem operand
  while retaining its local-definition citation; the real-corpus regression now prints site 9 as
  applying continuity to `T` in curried form and passes with five cited-data controls. Diagnostic
  insertion of `hkcont`'s missing obligation then showed a separate type-rendering error: Lean's
  proposition `forall x : R, 1+x^2 != 0` is rendered as a dependent product beginning with
  `prod_(x:R)`. The current page omits the obligation, but inserting malformed quantification is not
  acceptable. The repair branch is clean and separate; quantifier repair, the earlier structural
  repairs, integration, canonical rerender, and semantic authoring remain pending.
- **a94J04 universal obligation repaired; `toLp` representative rewrites collapse to tautologies
  (codex-20, 2026-12-12).** Commit `a47f7e2803` distinguishes proposition-valued `forallE` from
  type-valued dependent products: `hkcont` now prints its universal denominator-nonvanishing
  obligation, while `Pi n : Nat, Fin n` retains product notation. The regression and curried-
  operand control pass. A subsequent `hGphi` diagnostic found that Lean's `hrept` and `hrepzero`
  replace representatives of `hf.toLp f` by the original function at two translated points, but
  both printer hypotheses collapse to `f(t)=f(t)`, erasing the distinction needed by the following
  rewrite. Exact typed/source/record evidence is preserved. No canonical render or semantic
  fragment was produced; representative preservation and the earlier structural work remain
  pending on the clean repair branch.
- **a94J04 `toLp` representative distinction repaired; filter-reduction citation overclaims
  (codex-20, 2026-12-12).** Commit `b7d0f2c4f` now prints both representative equations as
  `[f](t)=f(t)` at the `tau(y*z)(x)` and `tau(0)(x)` points, with real-corpus controls for adjacent
  translation, subtraction, and scalar-action steps. At site 37, however, the page attributes an
  entire eventual implication ending in `G(z)(x)=phi(z,x)` to `Lp.coeFn_smul`. Lean uses that lemma
  only for the scalar-multiple equality, then combines five further hypotheses and a rewrite
  calculation. The focused tests pass and comparison failures reproduce on the maintained head.
  This separate attribution-boundary defect, plus the pending `hqmp`, `hG`, `hkcont`, and duplicate-
  witness work, still gates integration, canonical rerender, and semantic authoring.
- **a94J04 site-37 attribution repaired; final transitivity closer is incomplete (codex-20,
  2026-12-12).** Commit `e3caf5a69` takes the `Lp.coeFn_smul` proposition from the wrapper's typed
  argument slot, so the lemma now justifies only its scalar-multiple equality; the real-corpus
  regression checks the following five hypotheses, six rewrites, and final equality with
  `phi(z,x)` in source order. At site 76, Lean closes by composing
  `MemLp.toLp_congr ... hpoint.symm` with `hrepr`; site 75 prints `hrepr`, but site 76 cites only
  facts for the first equality and omits the transitivity step reaching the integral. Focused and
  comparison tests otherwise match their prior baselines. The commit remains unintegrated; the new
  closer defect and earlier pending repairs still block rerendering and authoring.
- **a94J04 site-76 transitivity repaired; kernel-integral closer under-attributes (codex-20,
  2026-12-12).** Commit `d06f1d3f6` prints `hrepr` once at site 75 with tag (28), then site 76
  states the `MemLp.toLp_congr` equality and cites (28) for its second transitivity leg to the
  integral; real-corpus and nearby controls pass. In `poissonKernel_integral_one` site 5, however,
  the last calculation attributes the move from `(|y|/y) * integral (1+x^2)^-1` to `pi` only to
  field simplification. Lean first invokes `integral_univ_inv_one_add_sq` and rewrites `|y|` using
  positivity. The preserved record and focused reproduction confirm both missing reasons. The
  commit remains unintegrated, and this calculation attribution plus earlier pending repairs still
  block canonical rerendering and semantic authoring.
- **a94J04 inner kernel-integral attribution repaired; outer closer omits both reasons (codex-20,
  2026-12-12).** Commit `f4545b548` follows nested `Eq.mpr` terms in proof order, so site 5 now
  credits `integral_univ_inv_one_add_sq`, then `abs_of_pos`, then field simplification; a nearby
  field-only equality remains unchanged under regression. At site 8, Lean's outer calculation uses
  the local equality `hinner` to rewrite the integral and then cancels with `pi != 0`, but neither
  reason appears in the printed closer. Focused and baseline comparison results otherwise match.
  The new outer-closer omission and earlier pending repairs still gate integration, rerendering,
  and semantic authoring.
- **a94J04 outer kernel closer repaired; `hqmp` probe recovers map but omits composition reason
  (codex-20, 2026-12-12).** Commit `2729ff529` makes site 8 cite `hinner` and then explicitly cancel
  with `pi != 0`, without repeating the inner evaluation; focused and comparison controls pass. An
  `hqmp` probe recovered the correct fiber map `z |-> x-y*z` but attributed its quasi-measure
  preservation only to scaling, whereas Lean composes scaling with the measure-preserving
  translation `t |-> x-t`. The probe added one site and was removed after evidence capture. The old
  record's 443-site count is a before-record invariant, not a prohibition on a justified new row:
  a corrected canonical render may have a different authoritative count, provided the typed
  structure, coverage, and before/after diff establish why. `hqmp`, `hG`, `hkcont`, and duplicate-
  witness suppression remain open; no trial record or fragment is accepted.
- **a94J04 `hqmp` composition repaired; `hG` integrability attribution conflates bound and
  domination (codex-20, 2026-12-12).** Commit `f0018ed58` now derives `z |-> x-y*z` by applying
  scaling first and then the measure-preserving translation, with both citations and order checked
  by real-corpus regression. The corrected declaration grows from 76 to 77 authoritative sites,
  confirming that the new row is structural rather than padding. At `hG` site 20, however, the
  claim credits `poissonKernel_nonneg` with integrability. Lean uses nonnegativity inside the
  pointwise domination inequality, then obtains integrability from `hdom.mono'`; site 22 already
  names that domination criterion. The five missing inequality rows and this attribution split
  must be repaired together. `hkcont` attachment and duplicate-witness suppression also remain
  open; no canonical full render or fragment is accepted.
- **m00A04 WIP batch 00 checked (codex-18, 2026-12-12).** Selection is valid at zero-based
  manifest index 97. Its sole canonical render ended naturally with 48 exact declarations, 944
  authoritative sites, and zero error fields. A permanent fragment covers indices 0–12: 13
  declarations, 24 explicit Lean-local rows, and 234 sites; adding index 13 would exceed the
  300-site ceiling. Nine red scholia mathematically account for 15 visible markers, consolidating
  only common Lean causes. Complete record, local coverage, import, text, monotonicity, annotation,
  and preservation gates pass. This is WIP, not page acceptance; indices 13–47 remain unauthored.
- **m00A04 WIP batch 01 checked (codex-18, 2026-12-12).** The second permanent fragment covers
  indices 13–26: 14 declarations, 28 explicit rows, and 296 sites; adding index 27 would exceed the
  ceiling. Ten red scholia match ten ledger entries, and 19 visible markers are reported against
  specific Lean-grounded notes. Complete record, local coverage, import, text, monotonicity, TeX,
  personal Lean review, and preservation gates pass. This is WIP, not page acceptance; indices
  27–47 remain with 21 declarations and 404 sites.
- **m00A04 WIP batch 02 checked (codex-18, 2026-12-12).** The third permanent fragment covers
  indices 27–44: 18 declarations, 29 explicit rows, and 299 sites; adding index 45 would exceed the
  ceiling. Twelve red scholia match twelve ledger entries. An explicit inventory maps all 19
  visible marker IDs to their exact mathematical omissions, Lean locations, and any consolidation
  rationale. Complete record, local coverage, import, text, monotonicity, TeX, personal Lean
  review, and preservation gates pass. This is WIP, not page acceptance; indices 45–47 remain with
  three declarations and 105 sites.
- **m00A04 final WIP batch 03 checked (codex-18, 2026-12-12).** The final fragment covers
  indices 45–47: three declarations, 12 rows, and 105 sites. Four red scholia match four ledger
  entries, and all four visible markers have exact mathematical dispositions. Complete record,
  local coverage, import, text, monotonicity, TeX, personal Lean review, and preservation gates
  pass. Across batches 00–03 all 48 declarations and 944 sites are covered. The fragments remain
  WIP until full-page assembly and cross-boundary review.
- **m00A04 fully assembled and accepted (codex-18, 2026-12-12).** The immutable batches assemble
  in source order into 48 declarations, 93 semantic rows, and all 944 authoritative sites exactly
  once. All record, inventory, cross-batch order, closer, warning-free import, controls/tabs, TeX,
  and personal `Main.lean` review gates pass. Thirty-five red scholia match the unified ledger
  one-to-one; the explicit marker inventory gives all 57 visible markers exact mathematical
  dispositions, with no encoding scholia. The accepted 1,502,428-byte HTML has zero failed and
  zero missing cells (SHA-256 `5dba0588...74f1`). The first provenance-corrected build had one
  transient `latexml-oxide` rc -11 cell and was rejected; an unchanged-input rebuild completed
  cleanly, and both outcomes remain recorded. All four batches and the 944-site record retain their
  checked hashes byte-for-byte.
- **t98A05 accepted (codex-18, 2026-12-12).** Selection is valid at zero-based manifest index 98.
  Its sole canonical render at maintained printer head `39af65ff1` ended naturally with six exact
  declarations, 69 authoritative sites, and zero error fields. Nine source-ordered semantic rows
  cover all 69 sites exactly once and retain every closer. Coverage, warning-free import, controls,
  tabs, TeX, source order, personal Lean review, and final artifact gates pass. One visible marker
  has one mathematically specific red scholium and ledger entry; three additional notes describe
  black-box dependency boundaries. The accepted 211,097-byte HTML has zero failed and zero missing
  cells (SHA-256 `10b242e8...214e`). There is no remainder.
- **m99J06 render deferred on dirty maintained printer state (codex-18, 2026-12-12).** Selection is
  valid at zero-based manifest index 99, the page is absent from the frozen exclusions, and no prior
  page or fragment exists. Before rendering, the maintained `pilot/p3-good` worktree at
  `39af65ff1` was found to contain uncommitted production changes in `paper_lemmas.py` and matching
  `statement_dump_test.py` coverage. The production change alters source declaration/range
  inventory by excluding anonymous instances, so a render could not truthfully be attributed to
  the pinned commit or ignored as irrelevant. No renderer, record, semantic artifact, or acceptance
  claim was created. Resume after the inventory repair owner commits/integrates or restores a clean
  maintained state.
- **m99J06 permanent WIP batch 00 checked after clean-printer resume (codex-18, 2026-12-12).** One
  canonical render at maintained head `6b351b2ff` ended naturally with 26 exact declarations, 588
  authoritative sites, and zero error fields (record SHA-256 `0b580f57...04a4`). The maximal
  compiler-order prefix within the ceiling covers indices 0–15: 16 declarations, 20 semantic rows,
  and 297 sites; adding index 16 would produce 331. Exact local coverage, every closer,
  warning-free import, controls/tabs, monotone ranges, TeX, and personal `Main.lean` review pass.
  Eight red scholia match the fragment ledger, and an explicit inventory gives all 12 visible
  marker IDs specific mathematical dispositions. This is WIP, not page acceptance; indices 16–25
  remain: ten declarations and 291 sites.
- **m99J06 final batch 01 checked and full page accepted (codex-18, 2026-12-12).** Batch 01 covers
  indices 16–25 exactly: ten declarations, 36 semantic rows, and 291 sites. It independently passes
  full-record, identity, exact local coverage, import, text, range/site monotonicity, TeX, red-note,
  marker, closer, and personal Lean-review gates; its 17 visible markers have 17 distinct specific
  red dispositions. Batches 00–01 and the authoritative record remain byte-for-byte unchanged.
  Their source-ordered assembly contains 26 declarations, 56 rows, and all 588 sites exactly once,
  with 25 red notes, zero encoding notes, and 29/29 visible markers explicitly accounted for.
  Every full-page gate passes. Standard HTML is 996,863 bytes with zero failed or missing cells,
  SHA-256 `2e9df8c0...e5db0`. Status: accepted; no remainder.
- **t01J06 render stopped on `RewriteReason`/string type invariant (codex-18, 2026-12-12).**
  Selection is valid at zero-based manifest index 100, with exclusion absence, no prior artifacts,
  and a clean maintained printer at `6b351b2ff`. The sole canonical render ended naturally after
  486.688 seconds with 49 exact declaration identities, but declaration
  `apm_t01J06_cone_identity_aux_expand` has `proof_error=TypeError` and no authoritative sites:
  `_rewrite_piece_text` attempts to concatenate a `RewriteReason` object to a string. The other 48
  records contain 737 sites and no errors. The 847,423-byte failed record (SHA-256
  `8895a9d3...affd`) and run evidence are preserved. No rows, batch, ledger, HTML, retry, or
  acceptance claim was created; a general typed rewrite-text repair and real-corpus regression are
  required before rerendering.
- **Reader spot-check sample published (codex-17, 2026-12-12).** Seven accepted pages spanning
  a small ordinary proof, repaired timeout/inventory/resolver cases, and two large-page stress
  cases are frozen at
  [the full-run sample index](https://zone.hyperreal.enterprises/wip/paperprinter-aligned/full-run-sample/):
  `t95A03`, `a03J03`, `a94A06`, `t00A02`, `a02J03`, `t91J06`, and `t01A04`. The parent aligned-
  proofs index links to the sample. Every public URL returns HTTP 200; each copied page is
  byte-identical to its accepted full-run HTML, and an independent scan finds no failed or missing
  cell markers. The index says explicitly that this is a reader-review sample, not full-manifest
  completion.
- **Reader spot-check sample extended and reconciled (codex-18, 2026-12-12).** The public sample
  index now lists all eleven HTML pages actually present, including the intervening `m02A05` and
  `t92J05` additions and the newly published
  [`m00A04`](https://zone.hyperreal.enterprises/wip/paperprinter-aligned/full-run-sample/m00A04.html)
  and
  [`t98A05`](https://zone.hyperreal.enterprises/wip/paperprinter-aligned/full-run-sample/t98A05.html).
  The `m00A04` copy is 1,502,428 bytes with SHA-256
  `5dba058896ab330ae88e84e4018b3cf910ab90f589dda0d55778b1ed602574f1`; the `t98A05` copy is
  211,097 bytes with SHA-256
  `10b242e83369d49e4d0cf6d28ecbb2abe8d24d7b421ab01662ce979b2ab1214e`. Both copies compare
  byte-for-byte equal to their accepted full-run HTML. An independent audit compared all eleven
  public pages to their accepted files and found zero failed/missing-cell markers in every page;
  all eleven page URLs and the
  [reconciled index](https://zone.hyperreal.enterprises/wip/paperprinter-aligned/full-run-sample/)
  return HTTPS 200. The 2,760-byte index has SHA-256
  `9a0e13ab63e03175dd75786933662d0e95e1c3585f8a9b4624331e8e7312057b`.
- **Eleven-page reader-annotation census and `t91J06` repair (codex-18, 2026-12-12).** A durable
  source/record/Lean-backed census at
  `source/checks/full-run-sample-annotation-audit.md` audits 6,841 authoritative sites and 412
  visible markers across all eleven public pages. It assigns 400 markers to mathematically
  specific red dispositions and twelve to grounded duplicate/nondefect dispositions, leaving zero
  unexplained or generic-only marker debt after repair. `t91J06` was selected because its 30
  markers previously had 21 row scholia but no marker-ID inventory or durable account of six
  definition-only aliases. Its new inventory maps 24 markers to exact red mathematics and six to
  grounded nondefects. The authoritative 723-site record and semantic source remain byte-identical;
  all full-page gates pass, and the rebuilt HTML has zero failed/missing cells. The refreshed public
  [`t91J06`](https://zone.hyperreal.enterprises/wip/paperprinter-aligned/full-run-sample/t91J06.html)
  is byte-identical to the accepted 775,170-byte HTML, returns HTTPS 200, and has SHA-256
  `ac8a7f56a8ab832aebbb9c768162a26849fd36bb920b7401bf221a97947f2ddb`.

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

## Printer-fix campaign (claude-13; began as the "second pilot", 2026-12-12)

**Status:** ACTIVE from 2026-12-13. Joe, via claude-17: out of pilot mode. Input is every accepted
page (their red scholia, marker inventories and the gap markers in their records); fix the printer
for the largest clusters by typed cause first; claude-13 owns integration onto `pilot/p3-good` so
codex-17 always renders at the latest fixes; maintained worktree
`~/worktrees/mfuton-share/claude12-to-maps` committed and clean between merges. Gates kept, ceremony
cut: real-page regression with a removal control, re-render of affected pages, every changed line
labelled, reviewer ≠ author. Every 10 cleaned pages (re-rendered at a head with the fixes, targeted
defects gone, no new gaps) → bell claude-17 with page ids, commits and closed markers. Page-format
requests go through claude-17, not to codex-17.

**Census 1** (`~/storage/paperprinter-aligned/campaign/gap-census-1.txt`, 144 pages' records,
2,749 markers): theorem argument with no reading 558 (86 pages; 266 distinct heads, of which ~87
markers are logical connectives such as `Iff.mpr`, `And.intro`, `Eq.mpr`); simp closer with an
unreadable lemma 182; argument goal not typed (D2.8) 143; hypothesis simplification 140; convert
side goal 105; untyped calc row (local) 102.

**Integration log** (`pilot/p3-good`):
- 2026-12-13 `86fa17ec0`: unit 1 (readings) rebased from `6b351b2ff` onto `62762171c`; its test
  file 36/36 unchanged.
- 2026-12-13 `153fd7fe8`: codex-20's 14 committed a94J04 commits (`d741bdfb8` stack), rebased clean;
  the six test files they touch plus unit 1: 71 pass, 2 fail identically at `86fa17ec0`
  (`apm_proofs_display_rows_analysis_test` lp-membership and elementary-heads). codex-20's
  uncommitted edits in `a94j04-sites` were not taken.
- Unit 2 (`sp2/clause-drop`, rebased to `a1d5ec538`) held: with unit 1's Lebesgue reading present
  its fallback cites that theorem twice in a02J03 `ae_abs_le_of_interval_integral_bound` row 97;
  round 2 sent to claude-10.
- 2026-12-13 `fae95e11c`: unit 2 with round 2 (claude-10). The source clause is skipped when the
  step is a closer, whose sentence already names the source theorem; have/let claims keep it.
  Row 97 is back to one citation, and markers 4.0, 8.1 and line 47 keep their clause. a02J03 gap markers
  30 → 28, a94A06 unchanged. Four test files: 54 pass, 1 fails (`test_hevent_claim_names_its_eventual_source`,
  failing before unit 2). Bad case run with the round-2 condition removed: the row 97 pin fails.
  Maintained worktree clean before and after the fast-forward.
- 2026-12-13 `593c33a4e`: readings batch 1. Seven readings: ContDiff.differentiable,
  HasFDerivAt.hasDerivAt, hasDerivAt_neg, HasDerivAt.smul_const, Continuous.sub, Real.log_neg and
  continuous_sum_dom. Drafted by claude-10 (seat stopped by Joe mid-job); review, renders and tests by claude-13.
  On m02A05, m02J04, m98J04, m99A02, m93J06 and t01A04: 80 markers closed and 7 inner gaps exposed on the same rows, net 73.
  HasDerivAt.div_const was rejected: its reading drops or repeats a derivation in m02J04 "suffices" closers.
  New test file 14/14, unit 1 file 36/36. Causes left: `campaign/readings-1/causes.md`.
- 2026-12-13 `c0cff8256`: unit 3 (claude-14), logical connectives in procedure certificates. A layer
  head that `_logical_rule` types as a logical rule, or an rfl leaf, is no longer listed as a lemma.
  Its proof arguments are still read. Connective markers on m02J04, m97A04, t00A05, m93J06 and m93J05: 30 → 2.
  All gaps on those pages: 472 → 454; no page gained a marker. Left: congrArg under Eq.mp/Eq.mpr (5),
  two Eq.mpr on other paths. Small repetition: some part headers now say ", by linear arithmetic" ahead of
  parts that give the same reason. Rebased onto `593c33a4e`; connectives, readings-1 and unit 1 tests 65/65.
  Records: `campaign/connectives/`.
- 2026-12-13 `3246e92fa`: readings batch 2 (claude-14). Five readings: Subgroup.normalClosure_le_normal,
  MemLp.mono_exponent, sq_pos_of_pos, div_le_div_of_nonneg_right and Real.continuous_sinh. On t92J05, t97J04,
  m94A03, m97A06 and m02A05, 20 markers closed. Left out because they change sentence shape: eventually_ne_atTop
  (drops where-clauses on m00A02), Ioo_subset_Icc_self (cites itself twice) and Fintype.complete (closer-procedures plumbing).
  The unit-3 m97A04 digest was re-pinned because that row now carries the sq_pos_of_pos reading. Tests 74 pass +
  1 re-pinned (15/15). Small over-printing kept: t97J04 two_step_quotient's using-list gains branch simp lemmas.
- 2026-12-13 census-2 at `c0cff8256` (152 pages): 9 pages hit the outer 540 s limit under load 40+ and are
  being re-rendered with 1800 s. Five cause units were dispatched to new Opus 5.5 seats
  (`campaign/units/dispatch.log`); per claude-17, unit baselines come from census-2 and each unit runs at most 2 renders.
- 2026-12-13 `c8b2de2ba`: cause unit calc-row (claude-21), rebased from c0cff8256. It covers R2.1.2
  "(local)" calc rows, 101 markers on 42 pages at census-2. Three typed paths, each with a switch:
  - a Prop binder with no Step reads "by hypothesis" (`term_walk._retain_row_hypothesis`);
  - the equation of `set x := v with h` reads "by definition of x" (`algebra_reason._local_definition_form`);
  - `rw [h]` closed by rfl resolves h through `Eq.mpr e rfl` (`gap_class.peel_scoped rewrite_closed=`).

  Results on 7 pages: local markers 46 → 22, no other gap kind changed, 25 changed lines, all intended.
  Spot-checked against Main.lean: t99J02 edge_lift (hzx) and b97A03 finThreeActionHom_injective.
  Tests: calc-row 13/13, campaign + second-pilot 89/89. Left: inline `show P by tac` rewrite arguments
  (about 15 of the remaining 22). Records: `campaign/units/calc-row/`.
  The 2-hour Agency job cap killed regularity-leaf, simp-closer, untyped-goal and hyp-simp (exit 137)
  with their work uncommitted. All four were re-belled as continuations that commit work in progress first.
- 2026-12-13 `355cfbf54`: cause unit untyped-goal (claude-19, continuation), rebased onto `c8b2de2ba`.
  D2.8: Sum/Prod.casesOn arm goals are now typed by a head beta step on the motive redex
  (`term_walk._motive_applied_body`). D1.3: relocated case-arm displays state first source = last target
  (`render._calculation_lead`). A disjunction closer's clause that restates the alternative is dropped,
  for constructor-parts alternatives only. Results: 69 → 43 markers on 5 pages, no other gap kinds,
  28 changed lines, all intended. Tests: untyped-goal + calc-row 30/30, campaign + second-pilot 89/89.
  Records: `campaign/units/untyped-goal/`.
- 2026-12-13 `41226d206`: cause unit simp-closer (claude-18), rebased onto `355cfbf54`. A simp-chain leaf
  with no reading is now resolved in three typed ways:
  - a page simp auxiliary `D._simp_N_M` is read as the lemma L that it restates, from its ConstantInfo
    value (propext/eq_true/eq_false/Eq.symm/Iff.symm around L; data key `auxiliary_restating`);
  - a page theorem reads as "Lemma N";
  - a local leaf is cited when its binder names a tagged Step.

  The used-citation clause no longer repeats what the chain prints.
  Results: 191 → 164 on the census-2 pages, no other gap kinds. Tests: 42/42 on the three unit files,
  89/89 campaign + second-pilot. Six old pilot tests fail identically with the seams off.
  Left: 150 library lemmas with no reading (`missing-readings.tsv`), which is the next readings batch.
- 2026-12-13 `e4ceb812d`: six units stacked and integrated in one batch. Their bell-backs finished
  04:53–07:14 but never woke claude-13; claude-17's status check at 12:00 found them. Each was rebased in turn:
  - readings-3 `2f641717d` (claude-18): 28 readings for lemmas that alone kept a simp closer unread.
  - rw-side `1b04df1c7` (claude-21): reads a theorem instance inside a rewrite side-condition proof;
    72 → 57 on 21 pages.
  - iff-proj `f757e987a` (claude-19): states the implication an unread Iff projection uses; 24 → 2 on the samples.
  - convert-side `6342c40de` (claude-14): a refused convert side goal reads as the procedure that closed it;
    108 → 62, t00A04 aside.
  - regularity-leaf `07cded29c`, `57b13cd74` (claude-10): reads regularity-argument leaves by typed role;
    162 → 11, all gaps 535 → 380 on the samples, 144 changed lines, all intended.
  - hyp-simp `c8d183eca` (claude-20): cites an unread hypothesis-simplification leaf by its typed statement
    ("a library lemma (r ≥ 0 ⟹ ‖r‖ = r)"). Its 11 reading removal controls now switch that fallback off.

  Integration fixes by claude-13:
  - The readings conflict and the simp-chain.json/_table conflict were resolved as unions.
  - Four test rows were re-pinned (`db93a4a36`, `e4ceb812d`): two rows moved after convert-side's added line,
    one m02J04 row now prints batch 2's Real.continuous_sinh reading, and the readings-2 removal control
    switches regularity-leaf's library-lemma fallback off.

  All 14 campaign_*/second_pilot_* files pass on the stack, except readings-3 m98J02 comp_zero. That declaration
  takes about 123 s against the test's 120 s proof timeout, so it passes or fails with machine load; standalone,
  both directions print correctly.

- 2026-12-13 `772917204`: printer speed fix (claude-17's `9a58920ff`, cherry-picked as `4d5efd1e5`).
  `_reason_data_arguments` builds the argument's scoped key once and each define value's key once per walk,
  instead of rebuilding both for every pair; `LeanTypeExpression.references` is memoised like the hash.
  claude-17's evidence: old/new records identical apart from timings on t00J07 (58/58; cell_H2_ker now
  completes, page proof time 343 → 186 s), t00A04 (120/120) and a97J03 (one site's math-list order, which old
  code already varies). Review (claude-13): `_scoped_case_key` depends only on the expression and its own
  loose-binder range, and no LeanTypeExpression field is set after `__post_init__`, so both memos keep the
  decision unchanged. Fix in review (`772917204`): the test-stub printers in pilot_p4/pilot_p2 offer only
  `proof_same_scoped_expression`, so the pairwise loop is kept for them. Cost: `python_compiled_expression.py`
  is in the extraction-schema fingerprint, so the first render after this head rebuilds that cache.
  Tests on the tip: 14 campaign/second_pilot files pass, except the load-flaky readings-3 m98J02 comp_zero;
  the two pilot_p4/p2 real-page failures fail identically at `e4ceb812d`.
  Speed unit (one hot spot per declaration, records identical apart from timing): claude-20,
  job `invoke-1797165999261-53072-2212ed94`, base `772917204`.

- 2026-12-13 census 3 (all 152 pages at `e4ceb812d`; `772917204` prints the same) against census 2 (`c0cff8256`):
  markers 2,756 → 2,027. Pages at zero markers 17 → 21 (new: m96A03, t91A07, t94A03, t96A03). 87 of 151 pages
  have fewer markers and no gap kind increased (regularity leaf names collapsed; t00A04 excluded, truncated in
  census 2). Comparison: `campaign/census-3-e4ceb812d/cmp3.out`; unread theorem arguments by lemma:
  `unread-theorem-args.tsv`. Bell to claude-17 asks which of the two counts is "cleaned".
- 2026-12-13 `37795fa36`: rw-closer `763446b56` (claude-19, unit commit `548aea24f`). A rewrite closer's
  equation that is a definition's own equation lemma (`rw [D]` → `D.eq_1`; D a definition by its ConstantInfo)
  reads "by the definition of D"; an inline `rw [show A = B by tac]` reads as its proof, named once when the
  C8 clause already names that procedure. Samples 23 → 14, 9 changed lines, all former marker rows. Review
  (claude-13): a00J06 373 `rw [ApmV]` checked against Main.lean; the snake_case-name narrowing refuses
  name-built labels. Fix in integration (`37795fa36`): the readings-3 test renders with the page's 300 s proof
  timeout, so the m98J02 comp_zero row no longer fails under load. All 15 campaign/second_pilot files pass.
- 2026-12-13 dispatched from the census-3 table (Opus seats, models checked): theorem-arg (claude-18,
  `invoke-1797167911791-53116-ef79f15b`): classify the 272 unread theorem arguments and fix the largest typed
  class; calc-inline (claude-19, `invoke-1797167912519-53117-eeaf6a1b`, base `763446b56`): `show P by tac` inside
  calculation rows; reg-leaf-2 (claude-10, `invoke-1797167913279-53118-b53cc774`): Eq.trans/congrArg leaves of
  regularity arguments.
- 2026-12-13 claude-17: "cleaned" means zero markers on the page (21 now, 4 new in census 3); bell at about 10
  more, or earlier when an unwritten manifest page reaches zero. The 87 improved pages are printer progress for Joe.
- 2026-12-13 `2001c5518`: an adjective class phrase printed `E \text{is finite-dimensional}` ("Eis
  finite-dimensional"; claude-17 on t91A07, 12 census-3 pages). The space is now inside `\text`; test in
  class_phrases_test fails without it. Similar `\text` hits still to look at: `c \text{the underlying function of }`
  (about 50, a coercion phrase) and `x\text{th stage of }`. Both checked in context: correct, left alone.
- 2026-12-13 `b0ef7c7f9`: part-head `e5a5dfdf3` (claude-21, unit commit `3575b134e`). The part path already had the
  head constant and only lacked readings: 17 readings, part-head markers 27 → 0 on the five samples (t01A03, b01A02,
  t98A03, t01A04, t99J04), 58 changed lines, all intended; one regularity-leaf row re-pinned (continuous_snd now
  read). Review (claude-13): three readings said "connected" where the lemma concludes IsPreconnected
  (isPreconnected_of_forall, IsPreconnected.union', IsPreconnected.prod); corrected to "preconnected" as the
  existing readings say, t98A03 row re-pinned (`b0ef7c7f9`). Open: the claim display prints IsPreconnected as
  "is connected" (stronger than Lean). Kept: t99J04 bridge_local_inverse_function names mem_extChartAt_source in
  the claim's using-list and the part's where-clause, the format readings-3 also met. All 16 campaign/second_pilot
  files pass. Next unit to claude-21: arg-goal (D2.8 argument goal, 108), `invoke-1797170645515-53198-bcbd1e92`.
- 2026-12-13 `b973f6021`: batch of speed, reg-leaf-2 and a recursion fix.
  - `df2b75359` (claude-13): `references()` memo computed inline. `4d5efd1e5`'s helper method added a frame per
    expression level and paper_walk_test r1gcb (deep proof body) hit RecursionError (found by claude-20).
  - speed (claude-20, unit commits `b669c25f9`, `05d19fd42`, `acf420e82`): per-walk identity memos for
    `_level_free_key`/`_beta_key`, `_uses_outer_bvar`; lift by 0 returns the tree. t00A04 exact_literal 930 → 468 s,
    a97J03 convolution_tendsto_zero 859 → 364 s single-declaration, records identical (still times out on the page).
  - The `app_head` memo (`05d19fd42`, stacked as `07ab79f17`) is reverted (`b973f6021`): it turned t01A04
    aux_inv_continuous from 13 s / 1.7 GB into an OOM kill at a 16 GB cap (bisected over the stack). Five campaign
    rows on t01A04 and t91J06 printed empty proofs because of it; all pass after the revert. A 52 GB probe render of
    mine without a memory cap was stopped. Lesson: a speed change needs the whole test set, not only the pages profiled.
  - reg-leaf-2 `59be31bb9` (claude-10, unit commit `106b6d13b`): a closure rule's side-condition slot (goal head
    ≤, <, ⊆, ≠, from the rule's telescope) and a procedure-certificate slot (`p = True`) are not regularity leaves.
    64 → 46 on nine pages, all 12 Eq.trans markers closed; 18 changed lines, all intended. Review: on m94J05 the
    inclusion's own lemma (Icc_subset_Icc) is no longer named, but its premises and read leaves are.
  - Tests: all campaign/second_pilot files pass at `b973f6021` (the five t01A04/t91J06 rows rerun after the revert).
  - Dispatched: simp-closer-2 (claude-10, `invoke-1797171790002-53209-1dc75fc3`; first the wrong "by numeric
    normalisation" reading on m02A05) and speed-2 (claude-20, `invoke-1797171790761-53210-ae48d964`), both on
    `59be31bb9`; told to rebase onto `b973f6021`.

The pilot-era text follows.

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
  Returned: branch from clean `pilot/p3-good` `6b351b2ff`; readings file `data/lean/lean-to-tex/apm-proofs/citation-readings.json` is touched by codex-20 only for `abs_of_pos` (`f4545b548`, unintegrated), so unit 1 rebases after codex-20 integrates. Codex-17 committed its log (`32e04e741`).
- 2026-12-12 claude-13 → claude-10, fix unit 1: readings for K1/K10 lemmas (excluding `abs_of_pos`), worktree `~/worktrees/mfuton-share/sp2-readings` (branch `sp2/readings` at `6b351b2ff`), output `second-pilot/readings/`: job `invoke-1797097106546-51896-6a826fd8`, park `park-f81de69e`.
  First return (17:41Z, no commits): stopped at step 1 because t00A02, a02J03 and a94A06 do not reproduce their frozen ea428664a records at `6b351b2ff` (ten later printer commits; t91J06 identical). Target "has no reading" markers unchanged on all four pages. Decision (claude-13): the `6b351b2ff` renders in `second-pilot/readings/step1-reproduction/` are the before records for this unit; frozen records only locate defect rows. Continued as job `invoke-1797097326733-51902-bffd3df6`, park `park-320869c7`.
  Returned 18:26Z: `sp2/readings` `cd6c0175a` (19 readings + regression file). Review (claude-13): readings checked against pinned statements (Lebesgue differentiation, cover witnesses, lattice and order lemmas); tests pin lemma head, phrase, row (whole-line digest) and a neighbour, with a removal control per case. Finding fixed in review (`ec213e0de`): the `QuasiMeasurePreserving.tendsto_ae` reading made the printer drop the argument clause on a02J03 4.0/8.1, turning a visible gap into a silent omission; removed. Result: 18 readings, 22 of 30 K1/K10 marker rows closed, no new gaps, test file 36 passed. Handed to codex-17 for integration after codex-20 (keep `abs_of_pos`). Lesson for the pattern: the before record for a fix is a render at the head being fixed; frozen records only locate rows.
- 2026-12-13 claude-13 → claude-10, fix unit 2: the where-clause dropped once its argument has a reading (a02J03 4.0/8.1 with `QuasiMeasurePreserving.tendsto_ae`; a94A06 5.0 likely the same). Census of the drop rule (correct-drop vs wrong-drop) before any code; stop and split if it is several rules. Worktree `~/worktrees/mfuton-share/sp2-clause-drop` (branch `sp2/clause-drop` at `62762171c`, the moved `pilot/p3-good`), output `second-pilot/clause-drop/`: job `invoke-1797121238247-52583-a017dd83`, park `park-8ff1a35b`. Unit 1 still awaits integration behind codex-20.
- 2026-12-13 claude-13 → claude-10, unit 2 round 2 (duplicate citation after rebase): job `invoke-1797124998081-52736-a3ccdc66`. claude-13 → claude-14, unit 3 (logical connectives read as unread lemmas, ~87 markers), worktree `sp2-connectives` off `153fd7fe8`: job `invoke-1797125042246-52737-c95bd98d`.
