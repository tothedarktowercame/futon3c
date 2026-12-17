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

## Capacity observation — 2026-12-17

- Host memory at observation: 251 GiB total, 137–138 GiB available.
- Existing serialized PythonEmit corpus: 471 modules, 1.2 GiB.
- Retained record sample, marker family: 20 pages / 328 declarations / 2.40 MB
  serialized; 7.46 MB peak expanded Python allocation; 0.05 seconds to load.
- Retained record sample, render-determinism family: 5 pages / 102 declarations /
  0.69 MB serialized; 2.18 MB peak expanded Python allocation; 0.014 seconds.
- The Python renderer already keeps DAG sharing, loads changed dependencies by
  need, and installs a 16 GiB process-tree guard. Its source records that a full
  corpus load took about seven minutes, which is an argument for sampled/by-need
  exploration rather than preloading everything.
- Honest hole: the available 1.2 GiB PythonEmit snapshot predates the neutral
  `const_surface` payload. Attempting to measure it through the current neutral
  loader parsed five modules with a 936 MB traced peak / 1.60 GiB process RSS but
  returned zero neutral declarations. That is not admissible proof-object
  capacity evidence. The pilot must emit or locate a current `const_surface`
  sample before choosing its batch-size ceiling.

The record evidence is enough to support fast rule discovery over representative
proofs. It is not yet enough to claim a safe in-memory population for current
neutral PythonEmit objects; that claim remains gated on the pilot measurement.

## Pilot capacity gate — passed 2026-12-17

The current neutral surface was emitted and retained for three representative
marker-family pages (`a03J01`, `a01A05`, `a92J01`): 74 declarations in 14.41 s.
Retained traced allocation was 19.73 MiB; transient traced peak was 206.11 MiB;
process peak RSS was 436.21 MiB. All three surface artifacts carry SHA-256
digests in `campaign/hot-gap-map-pilot/state.json`. This passes the 8 GiB
per-instance memory gate and the 13-core aggregate gate (the capacity phase used
one core). The next gate is a reversible marker-family rule and cold/hot output
equivalence on these three pages; no canonical artifact has been changed.
