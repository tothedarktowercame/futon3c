# PaperPrinter aligned-corpus publication theorem, v1

Status: proposed. No public deployment may claim this theorem until the
Alignment owner and an adversarial PaperPrinter reader have signed it.

## Operator request

Joe, 2026-12-14: replace
`https://zone.hyperreal.enterprises/wip/paperprinter-aligned/` with the real
aligned-proof material, kept current, so completed and pending proofs are
visible.

## Fixed statement

For every page in
`full-run-ea428664a/completed-449.txt`, the published index shows exactly one
of these evidence classes:

1. **A1–A7 completed (machine-qualified):** the page has an `accepted` row in
   `paperprinter-alignment-state.tsv`; the typed receipt, record, and HTML
   hashes in that row pass P2; and `sha256(html/<page>.html)` equals the row's
   accepted HTML hash. A mismatch is a hard publication failure, never a
   demotion to a legacy class.
2. **Legacy completed packet — awaiting A1–A7 qualification:** standard
   `html/<page>.html` and `source/<page>-run.md` both exist, but class 1 does
   not hold.
3. **Generated preview — awaiting packet/requalification:** standard HTML
   exists, but neither class 1 nor class 2 holds.
4. **Pending** (public label **No aligned HTML published**): no standard HTML
   exists. A render or partial batch does not promote the page.

The words “accepted”, “complete”, and “clean” are not inferred from an HTML
file, a marker count, or narrative text in a legacy receipt. Current workflow
sets (`active`, `next`, `cleanup`, `blocked`) are displayed separately from
the four evidence classes and come only from
`paperprinter-alignment-state.tsv`.

## Reading copies beside the proof release

Run `python3 scripts/publish_paperprinter_aligned.py --browse-previews` to stage
reading copies from the exact release author inventory. `browse/<page>.html`
is never a canonical proof path. A draft reads the exact committed author HTML
by hash as inert HTML/MathML, omitting author scripts, styles, and nonlocal links.
For the rest, the approved saved proof records supply a printer-only page without
an LLM or new Lean export: LaTeXML Oxide renders them, with the original escaped
printer TeX as a fallback when conversion does not retain all record headings.
A safely recoverable partial fragment can be shown separately, never spliced
into the printer text. Pages without approved records keep their Lean link.

The four recoveries pinned in `config/paperprinter-recovered-renders.json` are
exceptions to the approved-run lookup for reading only. Their complete record
sets match the declaration inventory exactly; failed downstream rule checks do
not erase the record files. The `a97J03` and `m99J04` line-range drafts bind to
the exact published Lean source hash; they are not site-complete review packets. The
preview TeX renderer escapes literal underscores in plain grammar-gap reasons,
groups stacked subscripts and superscripts (including derivative primes), wraps
operator names used in prose labels in inline math, and shows a square for a
saved summand with no base rather than inventing one. These repairs change the
rendered copy, not its saved TeX or the printer census. `t00A04` is a strict
witness: a single LaTeXML document must preserve all 122
ordered record headings without conversion errors. The original input TeX and
rule-check status remain separate from the HTML conversion result.

**Fresh render vs. saved-record preview.** A fresh render runs PaperPrinter
(`mfuton.lean.blueprint_render.statement_dump`) against named Lean/typed inputs
and emits new proof records. Converting retained records, even to new HTML or a
new table, is a preview rebuild, not a fresh render. For fresh records call
`paperprinter_browse.machine(..., fresh_records=True)`: it passes producer TeX
through unchanged (apart from the document preamble and record headings),
requires every proof and every ordered heading, and refuses converter errors
rather than falling back or applying the archive repair pass. The witness marks
`tex_input: raw-producer`; the caller still binds producer and source revision.
Converter cleanliness is not proof-content acceptance or a zero-gap claim.

The upstream repairs are in mfuton-share `c0e6d3c3f` and `101e3b848` on
`openai-21/paperprinter-source-tex`, with the same changes ported onto the
`ea428664a` full-run producer as `6dd7578aa` and `0099ed987`. The emitter handles
script composition, escapes text-mode diagnostics, fences typed math labels in
prose and selects series/evaluation operands by the Lean signature rather than
assuming reconstructed terms retain binder flags. In particular, `a92J04`
regenerates the actual series operand, not a square. The 26-declaration source
regression set across 14 pages converted with 93 errors before and zero after
on the R5 repair line and 78 to zero on the full-run producer line, with the
same ordered headings in each comparison and unchanged grammar-gap counts on
the full-run line. Strict receipts and `producer-replay-witness.json` are under
`~/storage/paperprinter-aligned/openai-21-source-tex/`. The wider R5 audit
(`before/raw-65` and `after/raw-65`) sampled 65 declarations; 64 returned usable
records on both sides, with 170 raw converter errors before and none after
(the after set combines the two repair checkpoints). One `m03J01` declaration
hit the 300-second producer limit on both sides and is not a successful replay.
This is a targeted replay using the retained typed corpus, not an all-pages
rerun at the current public Lean pin, producer adoption, or deployment. Saved
preview copies keep their compatibility path until they have new suppliers.

For an indexed declaration-table pilot, `paperprinter_browse.machine` accepts
`table_lean` and `table_ilean`. Generate the index with `lean --root=<scratch> -i
<index>` from the exact pinned source staged at `problems/<page>/lean/Main.lean`;
use the project's pinned Lean toolchain and dependency environment. An `.ilean`
does not attest which bytes were compiled: bind it to the actual source at
build time. The renderer joins exact qualified names, not last components,
and refuses incomplete records, overlapping source ranges, missing headings,
and converter errors. Its witness includes Lean and index SHA-256 hashes.
This opt-in renderer is not yet called by the release builder. A table built
this way is still a printer-only reading copy, not a step-aligned author draft.

Preflight against release `20261217T182250Z-ca817d947f0947bf`: the publisher's
LaTeXML Oxide renders all 2,605 usable headings of the 116 printer-only copies
in their original record order, with zero reported converter errors. The 20
exception pages were also rendered as local tables before release integration.
Use the following rules for those exceptions:

- `aunk03`: the render-time declaration ranges match a fresh index of the
  current Lean pin exactly. Keep the separately retained partial in Details.
- `a95A07`, `aunk04`, `aunk05`, `b90A01`: the saved records have exact ranges in
  the archived Lean source at `736c6f3f19c27cf4fe47ac2440aed86590774e12`, as
  cross-checked against the typed corpus's render-time declaration ranges.
  Use `archived_lean_revision` to show those ranges and flag the archived source;
  do not make old line numbers link to the current file. Keep the current pinned
  Lean link in the header. A current-source table needs a new targeted render.
- `m95J02`: for approved run `R5-2c375a1-blocked-m95J02-v3` and records SHA-256
  `97b505a863ba50a6d69e4a0db72f4f8f8939adc931dc396c652b3bfbf9ba25f0`, the index
  covers all 131 declarations but only 94 have usable proofs. The explicit
  `allow_missing_table_proofs` option keeps all 131 rows, marks the 37 missing
  cells, and still requires all available headings and zero converter errors.
  Do not substitute the 131-proof candidate: independent review `b36f4fa5`
  required deterministic audit serialization before promotion.

Follow-up preflight at the same Lean pin: the scratch run
`~/storage/paperprinter-aligned/openai-21-pinned-render-bcdbf583/` has fresh Lean
objects, typed exports, proof records, and current-source tables for `a95A07`
(35 declarations), `aunk04` (5), `aunk05` (1), and `b90A01` (24). These supersede
the four archived-source staging copies. Its `fresh-render-receipt.json` binds
the source, record, index and output hashes; the original files and release
are unchanged.
For `m95J02`, storage commit `901ef38307cb3e6183c8eb42cd4a74f8a3f4f385` supplies audit
v2 with checkout-independent artifact IDs. In two clean worktrees it reproduced
SHA-256 `92cb3b881d00caf6e1be99b7095936b7d78d62ebac5a43b7ddb1d478fe550296`.
A new render with the repaired producer reproduced all 131 candidate records
exactly except for timing measurements; its local table is complete and rendered
without errors. Keep this as preflight evidence, not an automatic canonical
supplier or acceptance change.

The release receipt binds the source and served bytes of each reading copy.
Unchanged manifest and inventory may carry forward the verified browse layer;
when changing either, refresh the inventory and explicitly rebuild previews.
`pages/`, acceptance artifacts, and the scheduler's `pending` classification
are unchanged by adding reading-copy links.

## Four columns on every reading view

An indexed reading-copy supplier changes presentation without changing the
release manifest, proof claims, or `pages/` bytes. Stage with
`--indexed-browse-supplier <bundle-directory> <receipt-sha256>` against the
bundle's named base release. The publisher checks the base manifest, author
inventory, prior view hashes, Lean revision, exact-index witnesses, and every
primary page's standard column header before accepting the staged tree. Do
not combine this with `--browse-previews`, which rebuilds the generic saved
reading copies rather than applying an indexed supplier.

The existing 223 canonical tables and 108 ordinary retained draft tables do
not need rebuilding. The supplier covers the 116 printer-only views and two
recovered source-range drafts. Use whole declarations where Lean and printer
records join by exact name. Put the two drafts' retained explanations in the
informal column; when a range is not inside one declared proof, show the range
as a separate, explicitly unpaired row of the same table. Blank informal or
scholia cells are not evidence of authorship. Partial fragments lacking this
join stay separately labelled in Details; they are not spliced into the
standard proof columns. Fresh machine records in a reading view do not promote
that page or replace scheduler inputs.

Staged `20261217T201347Z-ca817d947f0947bf` under
`~/storage/paperprinter-aligned/openai-21-unified-four-column/release-staging/`.
The independent `stage-verification.json` checks all 449 primary links and
headers, unchanged manifest and canonical bytes, 2,678 exact declaration rows
in the 118 updated views, all 17 retained source notes and eight separate
partial fragments. Raw producer TeX passes on the five regenerated pages
(`a95A07`, `aunk04`, `aunk05`, `b90A01`, `m95J02`), including all 131 records for
`m95J02`. The archived import environment used to index 26 byte-exact public
Lean modules is recorded as range evidence, not a fresh build of the dependency
closure. The supplier digest is
`4b2496fad9a6a4b5a1a3a2d20534c1f17f7ce20c86230ea70bc09f698aa0b4e1`.
The public `current` pointer is unchanged.

## The index is one page list

Each row puts the best available copy and its next recorded step together. Click
its page ID for the canonical proof, recovered draft, printer preview, or Lean
source, in that order. Row details preserve evidence without maintaining a
parallel review board or authoring area. Filters narrow this same list by page,
copy type, next step, or measured zero/nonzero/missing counts. The table shows
sortable census-7 gap counts and literal “page defect” counts on canonical
HTML; missing counts are shown as dashes, never zero. The totals refer to the
measured pages in the table, not to an audit of all proof defects. Historic QC
and printer counts are not proof acceptance.

The row actions reconcile scheduler `state.json` and `ready.jsonl` with the
retained inventory. A successor in the ready file is waiting for dispatch; a
named successor missing from both suppliers is a trace action, not a claim of
proof failure. For multiple entries on a page, precedence is dispatched work,
QC dispatched, QC waiting, then persisted ready work. Repeat repair recovery
means a retry of a recovery task, not new authoring. The index does not dispatch.

The dated stage is readable without the live feed. The same row fields can
refresh in place from the live-status updater when the manifest and inventory
hashes match and the scheduler tick is not older. Refreshing job status never
changes what opens or publication status. Refresh the retained Git inventory
separately as documented below.

## Authoring inventory for pages without published HTML

The dated `author-inventory.json` is an evidence inventory, not a release class,
QC outcome, or authoring throughput meter. It inventories the exact pending
rows of a release manifest and includes commit/path pointers for the strongest
retained evidence and separate blocker receipts. A rendered packet candidate
requires the author's ready-for-independent-review receipt and full-page-named
HTML whose bytes match the hash in that receipt at the same commit. This locates
candidate material; it does not adjudicate coverage or later repair/review,
and the publisher does not copy the candidate HTML into the public release.

To refresh against an unchanged artifact manifest:

```sh
W=/var/www/zone.hyperreal.enterprises/wip/paperprinter-aligned
A=$HOME/storage/paperprinter-aligned
python3 scripts/paperprinter_author_inventory.py \
  --manifest "$W/current/release-manifest.tsv" \
  --scheduler "$A/campaign/scheduler/state.json" > /tmp/author-inventory.json
python3 scripts/publish_paperprinter_aligned.py --author-inventory /tmp/author-inventory.json
```

If the artifact manifest is changing, use the new staged manifest as inventory
input instead. Inspect staging before adding `--publish`. The publisher binds
the JSON to the exact manifest, checks its staged and served SHA-256, and carries
forward the dated snapshot only when the whole manifest remains byte-identical.
The inventory scans retained `storage` Git history since 2026-12-15 under the
alignment run and campaign units paths; it does not infer completion from job
exits or inspect uncommitted files. Use the cited `commit:path` in `storage`
to recover the material and check subsequent blockers before independent review.

Release `20261217T171838Z-ca817d947f0947bf` added the first such inventory:
108 rendered packet candidates (49 with a later blocker receipt), 14 partial
artifacts, 58 pages whose strongest located evidence was a blocker receipt,
42 other checkpoints, and 4 pages without approved records or stronger evidence.
The release manifest and all published proof bytes were unchanged.

## Suppliers

- Manifest `M`: `/home/joe/storage/paperprinter-aligned/full-run-ea428664a/completed-449.txt`
- Artifact root `A`: `/home/joe/storage/paperprinter-aligned/full-run-ea428664a`
- Alignment state `S`: `/home/joe/code/futon3c/holes/excursions/paperprinter-alignment-state.tsv`
- Publication log `L`: `/home/joe/storage/paperprinter-aligned/publication-log.tsv`,
  append-only columns `utc, release_id, page, receipt_sha256, result`. P7
  creates it with exactly that header on first use and thereafter only appends.
- Published release manifest `P`: one immutable TSV per release containing
  page, ordinal, evidence class, workflow set, source path, byte count and
  SHA-256.
- Public root `W`: `/var/www/zone.hyperreal.enterprises/wip/paperprinter-aligned`

`M`, `S`, the publisher source, and every copied HTML file are hashed into the
release receipt. A release id is `<utc-compact>-<first 16 hex of sha256(P)>`;
the receipt records the full SHA-256 of `P`. Public updates create a new
immutable release directory and atomically repoint `current`; old releases are
not edited or deleted by the publisher.

## Ordered checks

P1. Parse `M`; require exactly 449 unique page ids in manifest order.

P2. Parse `S`; accept only the set names `accepted`, `active`, `next`,
`cleanup`, and `blocked`; reject unknown pages and duplicate `(set,page)`
rows. An accepted row must supply `receipt_path`, `receipt_sha256`,
`record_sha256`, and `html_sha256`. Require the receipt file hash and these
exact receipt tokens: `- Page: manifest <n>, \`<page>\`.`, `- Fresh record:
\`<record_sha256>\`.`, `- HTML SHA-256: \`<html_sha256>\`.`, and `A7 FINAL
CHECK OK page=<page> ` ending with `A6=PASS HTML=0/0`. A receipt frozen before
the 2026-12-15 renumbering may retain its historical `A8 FINAL CHECK OK` token;
its exact receipt hash must already be pinned by S and the receipt is never
rewritten. The manifest number in
the receipt must equal the page's 1-based line in M. `receipt_path` must be a
normalised relative path strictly inside `A/source/`, resolving to a regular
file that is not a symlink. Other sets use `-` for the four typed fields.
Display every cleanup row as provisional.

P3. Classify every page by the fixed statement. Require a disjoint, exhaustive
partition of `M`. Require every linked HTML source to be the regular file
`html/<page>.html`; review, resolver, and batch HTML never promote a page.
For accepted pages, re-hash that file and require the typed accepted hash.

P4. Build `P`, the index, and the complete release tree under
`/home/joe/storage/paperprinter-aligned/release-staging/<release-id>/`, outside
W. Re-hash every copied file and require it to equal `P`. Require every index
artifact link to resolve inside the staged release. The sole outbound-link
exception is the exact pinned public `apm-lean/problems/<page>/lean/Main.lean`
source link for each pending page, checked against the pinned Git tree and
labelled “Lean source only.” It does not supply any alignment evidence. The
release receipt binds the index hash (also checked in P6), browsing revision,
and the optional timestamped scheduler QC snapshot. Scheduler QC is keyed
by page ID, not by artifact hash, and does not supply A7 or A8 evidence.
Nothing enters W during P1–P5.

P5. Plant and catch these failures against a real fixture: missing manifest
page, duplicate page, fabricated accepted state, an accepted row pointing at
its legacy receipt, an accepted row pointing at another page's v2 receipt,
missing accepted receipt, wrong receipt/record/HTML hash, accepted HTML changed
after acceptance, missing HTML, a batch HTML for a pending page, a link
escaping the release, and a truncated or rewritten `L`.
Plant a P6 fetch failure and require `current` to resolve to the previous
release afterward.

P6. Publish only after P1–P5 pass. Atomically move the passed staged release
into `W/releases/`; failed P1–P5 builds remain in staging and are never served.
Move all pre-v1 material out of W to
`/home/joe/storage/paperprinter-aligned/public-archive-pre-v1/`; it is
preserved but no longer served. Atomically replace `W/current`, and make
`W/index.html` a fixed redirect whose exact bytes and SHA-256 are recorded in
the release receipt. Require `ls -A W` to be exactly `index.html`, `current`,
and `releases`; require `current` to be a symlink whose normalised target is
inside `releases/`; and require the index hash to equal the receipt. Fetch the
exact operator URL and one page from each nonempty evidence class. Require
HTTP 200, the release id, class totals equal to `P` (including an asserted
zero for empty classes), `b97A01` shown as current accepted, and `b98A01`
shown as pending/next. If any fetch or post-promotion check fails, atomically
repoint `current` to the previous release before recording failure in L.

P7. After each future A7 transition, run P1–P6 and append its result to `L`;
never edit the A7 receipt (or a frozen pre-renumbering receipt carrying the
historical A8 token). Machine acceptance stands if publication fails, but the
previous public release remains current and no further page may enter `active`
until publication succeeds. This keeps running the publisher separate from
proving A1–A7 while making stale public state visible and blocking advancement.
Before each append, record L's byte length and SHA-256 in the release receipt.
The next run requires the first recorded length bytes of L to equal that
recorded SHA-256; a mismatch stops before publication. A failed staged release
is retained but never linked; a retry creates a new timestamped release id and
never reuses or edits the failed directory.

## Recorded handoff — A1--A7 public labels

- Mission: `paperprinter-alignment-second-half`
- Spec: replace obsolete A1--A8 acceptance wording with A1--A7 machine
  qualification and identify A8 as later human qualification.
- Acceptance: wording changes only; evidence classes, membership, hashes, and
  publication checks are unchanged; 19 focused tests pass.
- Worker: codex-17
- Job: author commit `cba725b62`; independent review job
  `invoke-1797304439838-55534-a0fd12df` (codex-30).
- Bell-back: **CHANGES REQUIRED** at review commit
  `8b9ba77b5cf1ffe055be67c41f626462281cd0cd`: P7 still named the old A8
  machine trigger. Corrected by `9f6ccd39d` and test fix `9efb95bb5`;
  follow-up review job `invoke-1797304578541-55537-b62d412d`: **SIGN** at
  review commit `0c04c1d85f084f647671640d7da66253982a5262`, review SHA-256
  `3099a3b1e4a0a3b83d5922416d137ca2a8ce74011da56e7bf7959a2f40dfad47`.

## Recorded handoff — printer-census metadata consumer

- Mission: `paperprinter-alignment-second-half`
- Spec: consume the PaperPrinter-owned 152-row census supplier and sidecar;
  derive zero status from marker counts and add a separate public-index column.
- Acceptance: 74/78 printer counts and 1/220/0/228 publication classes remain
  separate; metadata cannot change evidence, workflow, pins, or receipts; all
  297 non-census pages say `not in this printer census`.
- Gates: content/path/hash validation, exact bad fixtures, warning-strict
  focused tests, distinct reviewer, and no deployment before both supplier and
  consumer receive SIGN.
- Worker: codex-32
- Job: `invoke-1797304989488-55563-10622b9d`
- Bell-back: initial implementation commit `3d27312da706d2fa01be4c768d40a80e880d2791`
  assumed all 152 census pages belonged to the 449-page publication manifest.
  Superseded as WIP after `t01A05` was proved to be a distinct census-only page
  listed in the canonical incomplete-19 supplier. Correction job
  `invoke-1797305230467-55573-dc93059f` returned correction commit
  `6fd8513493f9d6dd3d2309833e52898bcffd7017`. Independent consumer review job
  `invoke-1797305520166-55585-ee1ff333` (codex-30) pending. External supplier
  completion job `invoke-1797305527179-55586-4c1fbb76` (codex-33) dispatched
  supplier author job `invoke-1797305571783-55589-3ec74af7`, capped at two
  cores; review park `park-f7a3ae71-c5bc-42b4-82ee-b8cbeb49abaf` resumes with
  a distinct one-core reviewer. No deployment is authorised until both
  consumer and supplier receive SIGN.
- Consumer review `invoke-1797305520166-55585-ee1ff333` returned **CHANGES
  REQUIRED** at review commit `37a59eb0cdc1fb7eef0c15448e2d2e49f5dccc25`:
  census-only text and totals treated `t01A05` as zero unconditionally.
  Reviewer-fix job `invoke-1797305646088-55594-6d42e91c` must derive both from
  the validated marker count and add a swapped-distribution regression. The
  reviewer fixed it at implementation commit
  `98118883e82a271a0604fa090400512c09e5a75e` and returned **SIGN** at review
  commit `94bf794dd2b69bb0585473fac9641f4b8a647f58`, review SHA-256
  `d6ef3069095f6f31c2413d0ad8ecb76a05e554a8a37e113cf5c1c8c92ca21594`.
  Consumer gate complete; deployment still waits for supplier SIGN.

## Failures (append-only)

- 2026-12-14: the live site is a stale three-page demonstration and does not
  expose the 449-page manifest.
- 2026-12-14: existence of legacy HTML does not supply current A1–A7
  acceptance; publication must not conflate those facts.
- 2026-12-14: adversarial review R1–R8 rejected the first statement; the
  typed state fields, accepted-HTML binding, root-URL replacement, separate
  publication log, failure order, standard-HTML definition, and allowed set
  names above are the repairs.
- 2026-12-14: adversarial review S1 rejected a prose word scan as subjective
  and impossible over mathematical pages; P6 now enforces the exact public
  tree and redirect hashes. S2–S4 added manifest-position, receipt-path, and
  append-only-log checks.
- 2026-12-14: adversarial review T1–T3 found that staging inside W could serve
  a failed release, L had no prefix witness, and content-only release ids
  collided on retry. P4–P7 now stage outside W, roll back failed promotion,
  witness L's prefix, and use timestamped content ids.

## Signatures

- Alignment owner (codex-17): SIGN, 2026-12-14, contract
  `49b20fc30308b647f952ef49763ba13c2a26cbda153f2c0f114d12aee42e6b05`
- Adversarial PaperPrinter reader (claude-13): SIGN, 2026-12-14, Round 4
  review `a2b9bb99b1490a593a9703504bf84dfc63f8c02be9ce9bda6790a28a890b79f7`
- Operator (Joe): requested and authorised the publication mission above;
  theorem sign-off pending review.
