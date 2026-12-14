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

1. **Accepted (current A1–A8):** the page has an `accepted` row in
   `paperprinter-alignment-state.tsv`; the typed receipt, record, and HTML
   hashes in that row pass P2; and `sha256(html/<page>.html)` equals the row's
   accepted HTML hash. A mismatch is a hard publication failure, never a
   demotion to a legacy class.
2. **Legacy completed packet — awaiting A1–A8 requalification:** standard
   `html/<page>.html` and `source/<page>-run.md` both exist, but class 1 does
   not hold.
3. **Generated preview — awaiting packet/requalification:** standard HTML
   exists, but neither class 1 nor class 2 holds.
4. **Pending:** no standard HTML exists. A render or partial batch does not
   promote the page.

The words “accepted”, “complete”, and “clean” are not inferred from an HTML
file, a marker count, or narrative text in a legacy receipt. Current workflow
sets (`active`, `next`, `cleanup`, `blocked`) are displayed separately from
the four evidence classes and come only from
`paperprinter-alignment-state.tsv`.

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
release receipt. A release id is the SHA-256 of `P`. Public updates create a
new immutable release directory and atomically repoint `current`; old releases
are not edited or deleted by the publisher.

## Ordered checks

P1. Parse `M`; require exactly 449 unique page ids in manifest order.

P2. Parse `S`; accept only the set names `accepted`, `active`, `next`,
`cleanup`, and `blocked`; reject unknown pages and duplicate `(set,page)`
rows. An accepted row must supply `receipt_path`, `receipt_sha256`,
`record_sha256`, and `html_sha256`. Require the receipt file hash and these
exact receipt tokens: `- Page: manifest <n>, \`<page>\`.`, `- Fresh record:
\`<record_sha256>\`.`, `- HTML SHA-256: \`<html_sha256>\`.`, and `A8 FINAL
CHECK OK page=<page> ` ending with `A6=PASS HTML=0/0`. The manifest number in
the receipt must equal the page's 1-based line in M. `receipt_path` must be a
normalised relative path strictly inside `A/source/`, resolving to a regular
file that is not a symlink. Other sets use `-` for the four typed fields.
Display every cleanup row as provisional.

P3. Classify every page by the fixed statement. Require a disjoint, exhaustive
partition of `M`. Require every linked HTML source to be the regular file
`html/<page>.html`; review, resolver, and batch HTML never promote a page.
For accepted pages, re-hash that file and require the typed accepted hash.

P4. Build `P`, the index, and a release tree. Re-hash every copied file and
require it to equal `P`. Require every index link to resolve inside the release.

P5. Plant and catch these failures against a real fixture: missing manifest
page, duplicate page, fabricated accepted state, an accepted row pointing at
its legacy receipt, an accepted row pointing at another page's v2 receipt,
missing accepted receipt, wrong receipt/record/HTML hash, accepted HTML changed
after acceptance, missing HTML, a batch HTML for a pending page, a link
escaping the release, and a truncated or rewritten `L`.

P6. Publish only after P1–P5 pass. Move all pre-v1 material out of W to
`/home/joe/storage/paperprinter-aligned/public-archive-pre-v1/`; it is
preserved but no longer served. Atomically replace `W/current`, and make
`W/index.html` a fixed redirect whose exact bytes and SHA-256 are recorded in
the release receipt. Require `ls -A W` to be exactly `index.html`, `current`,
and `releases`; require `current` to be a symlink whose normalised target is
inside `releases/`; and require the index hash to equal the receipt. Fetch the
exact operator URL and one page from each nonempty evidence class. Require
HTTP 200, the release id, class totals equal to `P` (including an asserted
zero for empty classes), `b97A01` shown as current accepted, and `b98A01`
shown as pending/next.

P7. After each future A8 transition, run P1–P6 and append its result to `L`;
never edit the A8 receipt. Acceptance stands if publication fails, but the
previous public release remains current and no further page may enter `active`
until publication succeeds. This keeps running the publisher separate from
proving A1–A8 while making stale public state visible and blocking advancement.
A failed release directory is retained but never linked; a retry creates a
new release id and never reuses or edits the failed directory.

## Failures (append-only)

- 2026-12-14: the live site is a stale three-page demonstration and does not
  expose the 449-page manifest.
- 2026-12-14: existence of legacy HTML does not supply current A1–A8
  acceptance; publication must not conflate those facts.
- 2026-12-14: adversarial review R1–R8 rejected the first statement; the
  typed state fields, accepted-HTML binding, root-URL replacement, separate
  publication log, failure order, standard-HTML definition, and allowed set
  names above are the repairs.
- 2026-12-14: adversarial review S1 rejected a prose word scan as subjective
  and impossible over mathematical pages; P6 now enforces the exact public
  tree and redirect hashes. S2–S4 added manifest-position, receipt-path, and
  append-only-log checks.

## Signatures

- Alignment owner (codex-17): PENDING
- Adversarial PaperPrinter reader (claude-13): PENDING
- Operator (Joe): requested and authorised the publication mission above;
  theorem sign-off pending review.
