# Right action: browse, critique, extend

**Standing:** a disposable Ostrom-inspired Hazel exercise, not a canonical right-action module, an IG 2.0 adapter, or permission to release anything.

## Browse what exists

In `M-x right-action-dispatch`:

| Key | What you can do | What it establishes |
|---|---|---|
| `g` | Browse vocabulary; search for `Ostrom` or `governs` | `governs` is the existing Ostrom question token. |
| `c` | Compose `place → governs → check → residuals` | States a question and the view you want. **Does not run an Ostrom check.** |
| `t` | Open the type-theory design; search for `Ostrom` | Lists boundaries, rule fit, monitoring, conflict, revision, and nesting as separate obligations. |
| `b` | Run the existing `benefitPath` room | Checks a different, implemented combiner. It is not a commons-governance evaluator. |

The Xiaoxiang analogy is to *how you use the marks*: instead of asking what a speech move does, name what an action would require and what remains unwarranted. Arthur asks whether the pieces compose; Simondon asks whether they work together in a sustaining milieu; Ostrom asks who has authority to set, exercise, and revise the rules. A compatible export route is not a mandate to use it.

[Institutional Grammar 2.0 in the shortcode design](../../RIGHT-ACTION-SHORTCODE-DESIGN-V0.md#institutional-grammar-20-implementation) helps **state a rule**. [`futon3c.bizmodel.core`](../../../../src/futon3c/bizmodel/core.clj) has `regulative` and `constitutive` constructors. That is separate from an Ostrom-style **critique**: who recognizes the authority, how decisions are evidenced, who can challenge them, and whether the rule fits this commons. The current `governs` token does not connect those systems.

## Extend one local rule

Take a synthetic shared-trace commons. A proposed regulative statement is: **when an export is requested** (activation), the **release steward** (actor) **may** (deontic) **export a shared trace** (aim/object) **only with a recorded local permit** (execution condition). Otherwise keep it local. That fallback is a model outcome, not a formal IG `O` sanction. Critique the rule before filling: who counts as local, who can record a permit, and what happens if the permit is revoked? The toy check models none of those facts. Its inputs merely stand in for them.

1. **Declare the extension point.** Open [`commons-release.hz`](commons-release.hz) and find `let may_release : (ReleaseCase -> Bool) = ¿ in`. The type is the checker interface; the `¿` says its implementation is missing. The surrounding cases make the intended behavior inspectable before the implementation exists. On your own copy, declare additional holes only after stating what each should check and which cases distinguish good from bad fills.
2. **Open the review HUD.** From `commons-release.hz` in `hazel-mode`, press `C-c C-m` then `h`, or run `M-x hazel-commons-review` from anywhere. The left pane shows Hazel's program; the right pane shows the selected log and the replay outcomes. Use **Show replay / Show baseline** (`v` in the sidebar) to compare revisions. Select **Permit only** or **Always true** to replay a different variant. The log button (`l` in the sidebar) opens the selected input read-only below. For raw files without a replay, `C-c C-m` then `l` in the source buffer just browses sibling logs. [`fill.ndjson`](fill.ndjson) looks at revision 0, submits `update_definition` to the bare name `may_release`, and snapshots revision 1. It supplies `fun (c : ReleaseCase) -> c.decision == "permit"`. The `open` label includes the annotation, but the edit path is just `may_release`.

   ```sh
   room="$HOME/code/futon3c/holes/excursions/right-action-combiners/commons-release"
   cd "$HOME/hazel"
   ./hazel --built headless-session "$room/commons-release.hz" "$room/fill.ndjson"
   ```

   Read the JSON event lines (the CLI may also print startup diagnostics). Revision 0 leaves requested exports undecided. At revision 1, the hole is closed: the permit is `eligible-in-model`, both no decision and local refusal are `hold-locally`, and no request is `not-applicable`. The replay does not rewrite the `.hz` file.
3. **Try the bad fill.** Select **Always true** in the sidebar, or replay [`always-true.ndjson`](always-true.ndjson) from the same baseline. This alternate log sets `code` to `fun (c : ReleaseCase) -> true`. It closes the same hole and type-checks, but makes both no-decision and refusal cases eligible. A hole-free program is not necessarily a good governance rule.
4. **Choose a next obligation, not an all-purpose `governs` Boolean.** For example: add a named hole for checking that a decision is in scope and still current. Add expired-permit and wrong-resource controls before writing the check. Decide whether a failed check means missing evidence or a contrary decision, then expose that distinction as an output residual. Do not replace an absent real witness with a program hole or an invented permit.

The three layers remain separate: `¿` is an unfinished **checker**; a missing or refused decision is an **input or result of the check**; an actual permit is a **recorded act of the commons**, outside this synthetic room. The Transient only opens the guide; authoring the room and submitting its fill are still separate file/protocol steps, not a general Emacs structural editor.
