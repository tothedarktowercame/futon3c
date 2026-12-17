# Hot gap-map proposal

Mission: `paperprinter-alignment-second-half`

## Proposal receipt

- Classification: repeated gap families currently enter the scheduler as independent page jobs.
- Evidence: the live board groups queued production tasks by family; the current largest candidate is the marker/converse/disposition family.
- Existing mechanism: `mfuton.lean.render_book.warm_broker` owns a persistent warm extraction/render process; `lean_session.Session` retains environments and typed structures; the render-book path already supports changed-node rendering and node splicing.
- Current displacement: PaperPrinter campaign scripts invoke `mfuton.lean.blueprint_render.statement_dump` in a fresh Python process per page and persist `.records.jsonl`.
- Proposed act: load the retained formal structures for one family into one warm worker, apply one pure repair function across the selected affected nodes, and serialize only the changed node/page artifacts.
- Cost boundary: one pilot family, at most 13 cores, no corpus-wide rebuild, and no replacement of canonical artifacts before the gate below passes.

## Execution gate

At act time, re-derive the family membership and input hashes. Refuse with
`hot-map/input-drift` if either differs from this receipt. On one representative
page and one ordinary page, compare the hot-map output with the existing cold
path at the formal-record and rendered-node boundaries. Refuse with
`hot-map/non-equivalent` on any unexplained difference. If equivalent, map the
repair over every affected page and require an independent page-local PASS for
each affected page. No check outside the affected set is implied.

## Closure measure

Report affected pages, hot versus cold wall time and core-seconds, exact output
digests, candidate closures, independent PASS count, and any page-local
exceptions. A family is closed only when every affected page has a PASS or a
typed exception.
