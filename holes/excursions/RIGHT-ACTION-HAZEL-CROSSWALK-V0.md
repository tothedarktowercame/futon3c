# Right action: theory → Hazel → implementation

**Audit snapshot: 2026-12-18.** Start at the [Capacity Herd demo](https://zone.hyperreal.enterprises/wip/capacity-herd.html#action-buildout-diagram), then look sideways at representative rooms and implementation seams. This is an index of what is implemented and what stands behind each result, not a catalogue of all Cascade rooms or evidence that the whole theory is implemented.

For the reverse question—**what does the current build do that this language fails to describe?**—see the [as-built Lexicon fit check](RIGHT-ACTION-AS-BUILT-V0.md): bells, test warrants, minus40 and DiagramProver.

## Open it in Emacs

`M-x right-action-dispatch` opens the Transient used to browse the herd's action-language layer:

| Key | Surface | What it does |
| --- | --- | --- |
| `g` | Sentence slots | Browse the 20 constructor, question, direction and view tokens. This is a skeleton, not the theory vocabulary. |
| `m` | Theory vocabulary | Browse the ten design judgments and distinguishing terms; `RET` goes to the source in the type theory. Also available as `m` inside `g`. |
| `c` | Sentence | Compose subject → question → expected account → view; frames an inquiry, doesn't check it. |
| `n` | Nested construction | Assemble six possible primitives into a tree. Emacs computes provides/requires by collecting leaves, an additive diagnostic vector, and named synergies; this is not Hazel port checking or evidence of temporal order. |
| `b` | `benefitPath` | Run Hazel on the four-case fixture and browse the returned account. |
| `e` | Construction search | Evolve ordered Right Action terms through three Hazel-checked generations. Separate Emacs experiment; not what the Herd page runs. |
| `t` / `i` / `x` | Documents | Type-theory design / this crosswalk / Commons exercise guide. |
| `u` | [Uptake investigation queue](RIGHT-ACTION-UPTAKE-QUEUE-V0.md) | Existing features, ordinary occasions for use, and the questions still open about use and substitutes. |
| `a` | [Review Account(FUTON)](RIGHT-ACTION-FUTON-ACCOUNT-V0.md) | Read-only QA view. `TAB` / `RET` on a reading or obligation opens its generated Hazel input; separately labelled source and account-note links open evidence or prose. `g` refreshes. |
| `v` | Run Account CI | The existing `make check-futon-account` in a compilation buffer. A pass is not operator approval. |

That's separate from `C-c C-m` **inside** `hazel-mode`, which opens buffer-specific controls. `M-x hazel-commons-review`, `M-x hazel-incubator-review`, `M-x hazel-type-slicing`, `M-x hazel-wm-room`, `M-x hazel-cascade-review`, and `M-x hazel-notice-pilot` go directly to their respective examples.

**Later packaging idea (not a rename or release plan):** `haz.el` as the public name for the Emacs Hazel package, with 🍔 in the README. Keep the current `hazel-mode` entry points while the package is still in development.

## Start at the page: three artifacts, not one checked derivation

| What you see | Where it actually comes from | What was checked |
| --- | --- | --- |
| **Hazel checked:** `benefitPath` | [Hazel source](right-action-combiners/benefit-path-v0.hz) · [operations](right-action-combiners/look.ndjson) · [transcript](right-action-combiners/transcript.ndjson) · [receipt](right-action-combiners/receipt-v0.json) · `b` in Emacs | A proposed path, with separate path-observation, participant-confirmation and harm-review residuals. Four declared cases give residual counts **3, 2, 1, 0**; only the last sets `benefit_certified=true` **in the fixture**. No actual beneficiary observation is authenticated by this program. |
| **Typed construction diagram:** `sequence / evidence / contain / parallel` | Diagram emitted by [`render_evolution_wrapup`](../../scripts/cascade_live_page.py); counterpart exploratory workbench in [`right-action.el`](../../emacs/right-action.el), `n` | The page presents a grammar projection; the Emacs workbench computes its own finite summary. Neither is an executable Hazel implementation of those four combiners. A supplied `community-authority` primitive is not a grant of authority. |
| **Bloom / mixed / doom**, including 93.75% | [`capacity_outcome_model.py`](../../scripts/capacity_outcome_model.py) `scenario` and [`capacity_evolution_experiment.py`](../../scripts/capacity_evolution_experiment.py) `evolve` / `experiment` | Python teaching model and deterministic configuration search over declared synthetic inputs. The 93.75% panel uses 160 draws (population 25, coordination 50%, `stewarded`, shock 35%). No `.hz` room computes this result and no live population benefit follows. |

**Audit check:** the deployed HTML names the SHA-256 of the local receipt; source, input, transcript and verifier match the receipt's digests. A fresh built-headless replay returned the same JSON event rows as the retained transcript and passed `verify.py` with warnings treated as errors. This check is about the replay, not the Python model or the broader social claims.

## Theory-to-code crosswalk

The [design](RIGHT-ACTION-TYPE-THEORY-V0.md#3-judgment-modules) proposes `subject ⇒ account ▹ residuals`. Read across a row: **a design word, an executable operation, and an actual system witness are different things.** “Not found” below is limited to the audited surfaces.

| Theory judgment | Closest implemented surface | Boundary / missing connection |
| --- | --- | --- |
| **Arthur: components combine** | Emacs `n` constructs a tree and summarizes leaf requirements. Incubator `incubator-arthur-simondon.hz` (`~/applications/mozilla/`), `stage` / `combine`, actually composes stages by matching output and input labels; an incompatible control accumulates a port gap. | Incubator's string-port model is executable; the herd diagram's generic operators aren't. No audited binding from those ports to running FUTON service interfaces. |
| **Simondon: concretizes / associated milieu** | Emacs `right-action--construction-account` calls selected co-occurrences “concretizations.” Incubator `concretize` / `associate` separately test route run, contributor control, attribution, upkeep and feedback; `assess` returns coherence and recurrence results. | The Incubator HUD shows two submitted plans and four synthetic controls. The predicates inspect supplied fields; they do not observe a maintained recurrent system or turn application prose into evidence. |
| **Cybersyn: coordination across levels** | The herd Python model uses a synthetic coordination setting with load/maintenance trade-offs. Existing WM rooms and Clojure process code describe control/action stages at another seam (see below). | Not an implementation of the design's variety, escalation and local autonomy judgment. Don't identify a scalar coordination input with a witnessed recursive channel. |
| **Illich: access, user control, refusal, dependency** | Grammar vocabulary; Incubator models contributor control and a bypass; Commons Release has a refusal control. | Partial overlap, not an executable Illich account of access, dependence or monopoly. |
| **Ostrom: place governs a resource/practice** | Emacs `governs` composes the question. [Commons Release](right-action-combiners/commons-release/README.md) tests one modeled permit rule. [Clojure IG 2.0](../../src/futon3c/bizmodel/core.clj) has `regulative`, `constitutive` and `run-record` (event matching). | Three separate surfaces. No audited adapter evaluates `governs` against IG events or checks authority, monitoring, conflict, revision and nesting as a whole. |
| **Max-Neef: holder-specific needs and satisfiers** | Herd Python `NEEDS`, `HOLDERS`, and per-holder/need thresholds operationalize non-substitutability in the teaching model. | Python, not Hazel; synthetic threshold results don't witness a holder's actual experience, nor a general satisfier account. |
| **Lucas: participant knowledge & alternative production** | Design/grammar inquiry about who contributes production knowledge and how alternatives are formed. | No standalone executable judgment found in this slice. Participant confirmation in `benefitPath` isn't participatory alternative design. |
| **Mondragón: enterprise, education, capital, federation** | Design/grammar inquiry; Incubator `triangle-cubed-proposed` is a plan assessed by the Arthur/Simondon room. | Neither a federation checker nor a witness that participatory capital or education arrangements operate. |
| **AIF / Xiaoxiang: inference and action transition** | `~/hazel/demo/substrate3-notice.hz` exercises a real structural fill and stale rejection. WM rooms model selected action, assurance and runtime distinctions. Clojure [`aif/stack_generator.clj`](../../src/futon3c/aif/stack_generator.clj) `=step` and [`wm/runner_service.clj`](../../src/futon3c/wm/runner_service.clj) `prepare-aligned-runner-opts!` are adjacent system entrypoints. | Those are process and alignment surfaces, not automatic translators from right-action theory to running code or proof of social warrant. |
| **Benefit/harm: contribution for a particular holder** | The herd's checked `benefitPath` is the executable slice. The Incubator fixture explicitly leaves benefit unassessed. | No counterfactual, persistence, or independent effect measurement is discharged merely by evaluating case inputs. The herd Python distribution is a different artifact. |

## Nearby `.hz` families worth indexing separately

| Family | Representative artifact and navigation | What to look for |
| --- | --- | --- |
| **Herd right-action demo** | `benefit-path-v0.hz`, `right-action-dispatch b` | Closed program, open evidence obligations represented as values. |
| **Extension / contrast** | `commons-release/commons-release.hz`, `hazel-commons-review` | Explicit r0 program hole → either accepted r1 fill. Refusal and missing-decision results distinguish the variants; neither authorizes release. |
| **Type probe fixtures** | [type-slices](right-action-combiners/type-slices/README.md), `hazel-type-slicing` | Analyzer mismatch, synthesized vs expected, incomplete accepted program, and same-type governed/bypass controls. Hand-authored probes. |
| **Application model** | `~/applications/mozilla/incubator-arthur-simondon.{hz,md}`, `hazel-incubator-review` | Code predicates, case output, and separately linked submitted text. Source text is context, not a runtime witness. |
| **Core interaction fixture** | `~/hazel/demo/substrate3-notice.{hz,ndjson}`, `hazel-notice-pilot` | Revision-aware editing and typed accept/refuse seam; no general right-action semantics. |
| **WM specification and alignment** | `~/hazel/demo/wm-*.hz`, `hazel-cascade-review` for the pinned holder; [Cascade Live](https://zone.hyperreal.enterprises/wip/cascade-live.html#wm-hazel-workspace) for broader workspace inventory | Mixed kinds: finite predicates/falsifiers, declared fact projections, alignment/manifest aggregators. E.g. `wm-hazel-lean-crosswalk-v1.hz` contains named assertions; executing those literals does not look up Lean declarations. The pinned `wm-aligned-build-current-v1.hz` accounts for **54 discharged / 9 residual of 63**, with one runtime witness missing; use the holder receipt for standing, not a hole count. |
| **Cascade room/log corpus** | `~/storage/cascade-live/{rooms.json,wm-limits/,hazel-harness/}`; `hazel-wm-room` opens `scan-more-than-one-key` | Source baseline, operations and external manifest/receipt have different meanings. `scan-more-than-one-key` is an inspectable example, not a census. |

## Emacs follow-on: evolve actual checked terms

`e` starts a bounded search, or use `e` from a construction composed with `n` to add that term as a seed. The small ordered AST uses `work-events`, `trace`, `public-evidence` and `funded-care` at most once each. The driver keeps three designs and produces one-edit neighbors by insertion, deletion or adjacent swap; duplicates keep their first recorded lineage. Each generation is a fresh Hazel `look` over a generated batch of terms using [the checker fixture](right-action-combiners/construction-search-prefix.hz). The review lists every candidate, its parent and mutation where applicable, the checked ports and residuals, and the ones kept. `TAB` / `RET` on a term jumps to its exact check in the printed batch. `a` reruns the same seed set with the other fixed authority input.

The ranking is a toy objective: fewer residual kinds, more of the two target ports (evidence and care), then fewer stages. A residual-free partial result is not goal completion. **Authority is a fixed externally supplied Boolean in each run, not a mutable gene.** The accepted Hazel program can report model residuals. Under the default `not supplied` setting a trace can supply evidence but `funded-care` remains unsupported; under the explicitly synthetic `assumed` comparison the search can reach both. No probabilities, operational authority, or changes to the page, the registry, or backlog. A backlog bridge would need read-only work-item IDs plus evidenced inputs/outputs rather than interpreting ticket prose or treating dependencies as permission to proceed.

## Specification seam: authority, theory, and benefit

This is a source audit, not a fresh conformance run. The available [authority-room notes](../../../../hazel/demo/README-specification-authorities.md) and `specification-authorities.json` say **who owns which verdict**: Lean for War Machine, JVM invariant records for FUTON, and participant-recognised contracts for Triangle Cubed. The FUTON row points to `missions-reach-benefits` as evidence. `specification_authority_observe.py` does not fetch that endpoint or carry the certificate's per-item benefit paths into the authority projection. The adjacent Triangle Cubed research model does ask about benefits and authority, but is explicitly research, not an Arthur–Simondon–Ostrom judgment or a contract.

The separate [`missions-reach-benefits` producer](../../src/futon3c/cascade/mission_benefit_invariant.clj) does thread *some* benefit metadata: the [store graph rule](../../src/futon3c/cascade/store_links.clj) defines target capabilities via `of → population` and permits `item → builds → target` or one positive `enlarges` hop. The JVM certificate retains reached item IDs, benefit IDs, path edges, source and a typed unreached remainder. The [Hazel certificate adapter](../../../../hazel/demo/mission_benefit_certificate_adapter.py) projects the invariant status, counts and certificate ID; it doesn't expose the per-item paths or the holder/gain/evidence record. This is reachability for the producer's **open-work-item scope**, not proof of realised benefit, not a historical build/mission audit, and not yet the theory layer.

A proposed join to validate before building a new adapter (see the [worked Proof before credit slice](RIGHT-ACTION-PROOF-BEFORE-CREDIT-SPEC-V0.md) for the implementation, theory judgments, benefit path, and DiagramProver boundary):

```text
implementation / mission ──realises or proposes──► typed construction
  ──theory obligation + account or residual──► capability
  ──existing benefit path──► named population / holder and claimed gain
```

Keep the owner and evidence reference on each judgment, not on the chain as a whole. In particular, a failed or unwitnessed Simondon check must not be hidden merely because there is a benefit edge; an absent benefit path must not erase a technically well-described component. Try one existing feature and a negative control (for example, a current failing test record versus a warrant) before generalising. The authority room remains a projection; no new verdict authority is implied by joining the records.

## Extend the crosswalk horizontally

For each design judgment record the **exact input**, **executable symbol or none**, **result/residual**, **bridge to a system symbol or none**, and **standing** (vocabulary / synthetic replay / declared-input projection / externally bound receipt / runtime observation). This makes an absent bridge visible without turning it into a task to go and find an anecdote. The most concrete missing bridge exposed by the page is from the *diagram's four operators* to executable checks and then to FUTON components; the current `benefitPath` receipt supplies neither bridge.
