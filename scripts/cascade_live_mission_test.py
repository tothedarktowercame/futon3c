#!/usr/bin/env python3
"""Focused tests for mission-specific Cascade Live projection semantics."""

import importlib.util
import pathlib
import unittest


HERE = pathlib.Path(__file__).resolve().parent
SPEC = importlib.util.spec_from_file_location("cascade_live_page", HERE / "cascade_live_page.py")
PAGE = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(PAGE)


class TransformationClaimsTest(unittest.TestCase):
    def test_map_highlight_does_not_expand_for_a_selected_room(self):
        self.assertIn("#map:target {", PAGE.CSS)
        self.assertNotIn("#map:has(:target)", PAGE.CSS)
        self.assertIn("grid-template-columns:minmax(0, 22rem) minmax(0, 54.4rem)", PAGE.CSS)

    def test_cascade_fit_authority_pins_composition_sources_and_eight_moves(self):
        authority = PAGE.cascade_fit_authority()
        self.assertEqual(7, len(authority["sources"]))
        self.assertEqual(10, len(authority["composition"]["edges"]))
        self.assertEqual([row[0] for row in PAGE.CASCADE_FIT_ROWS], authority["transformations"])
        self.assertTrue(all(len(source["sha256"]) == 64 for source in authority["sources"]))
        self.assertEqual(64, len(authority["composition_sha256"]))

    def test_cascade_overview_has_seven_nodes_ten_typed_edges_and_drilldowns(self):
        cards = {node["ui_fit"]["target"]: object()
                 for node in PAGE.cascade_fit_authority()["composition"]["nodes"]
                 if node["ui_fit"]["target"] and node["ui_fit"]["target"] not in
                 {"map", "map-key", "page-promises"}}
        panel = PAGE.render_cascade_overview(cards, PAGE.cascade_fit_authority())
        self.assertEqual([], PAGE.check_cascade_overview(panel))
        self.assertEqual(7, panel.count('class="cascade-node '))
        self.assertEqual(10, panel.count('class="cascade-edge"'))
        self.assertEqual(1, panel.count('class="cascade-node fit-unmapped"'))
        self.assertTrue(PAGE.check_cascade_overview(panel.replace('data-edge-count="10"', '', 1)))

    def test_cascade_fit_panel_names_theory_data_reading_and_causal_boundary(self):
        cards = {anchor: object() for _move, _reading, anchor in PAGE.CASCADE_FIT_ROWS
                 if anchor != "gap-index"}
        registry = {"rows": [{"event_id": "one"}],
                    "nodes": {"hall/a": {"node_kind": "hall"},
                              "room/a": {"node_kind": "room"}}}
        authority = {"sources": [
            {"id": "cascade-live/generate-the-campus-with-a-small-cascade", "sha256": "a" * 64},
            {"id": "cascade-live/declare-the-causal-reading-separately", "sha256": "b" * 64}],
            "transformations": [row[0] for row in PAGE.CASCADE_FIT_ROWS]}
        panel = PAGE.render_cascade_fit_square(cards, registry=registry, authority=authority)
        self.assertEqual([], PAGE.check_cascade_fit_square(panel))
        self.assertIn("1 immutable events · 1 halls · 1 rooms", panel)
        self.assertTrue(PAGE.check_cascade_fit_square(panel.replace("Reality-data", "", 1)))

    def test_spatial_address_has_compact_fragment_alias(self):
        self.assertEqual("F2.13", PAGE.spatial_address_alias("F 2.13"))
        self.assertIsNone(PAGE.spatial_address_alias(None))

    def test_holder_transition_keeps_passes_and_exposes_failed_residual(self):
        row = {
            "kind": "holder-transition", "predecessor_revision": "r1", "revision": "r2",
            "checker_results": [
                {"checker_id": "crosswalk", "status": "pass"},
                {"checker_id": "denominator", "status": "fail",
                 "residual_ids": ["residual/missing-denominator"]},
            ],
        }
        preserved, changed, invalidated = PAGE.transformation_claims(row)
        self.assertEqual(["checker remains passing: crosswalk"], preserved)
        self.assertEqual(["holder revision: r1 → r2"], changed)
        self.assertEqual(["residual/missing-denominator"], invalidated)

    def test_relation_does_not_invent_unrecorded_claims(self):
        self.assertEqual(([], [], []), PAGE.transformation_claims({
            "kind": "relation-recorded", "relation_type": "archives"}))

    def test_relation_preserves_explicit_claims_only(self):
        row = {"kind": "relation-recorded", "preserved_claims": ["p"],
               "changed_claims": ["q"], "invalidated_claims": ["r"]}
        self.assertEqual((["p"], ["q"], ["r"]), PAGE.transformation_claims(row))

    def test_completion_expression_respects_negative_assertions(self):
        room = """let live_one_hot_fallback_used = false in
let later_trial_epochs_use_one_hot_fallback = false in
let clojure_aligned =
  live_one_hot_fallback_used == false &&
  later_trial_epochs_use_one_hot_fallback == false
in
(clojure_aligned, live_one_hot_fallback_used,
 later_trial_epochs_use_one_hot_fallback)
"""
        self.assertEqual([("clojure_aligned", True)], PAGE.hazel_completion_results(room))

    def test_false_named_completion_remains_a_gap(self):
        room = """let evidence_present = false in
let row_complete = evidence_present in
(evidence_present, row_complete)
"""
        self.assertEqual([("row_complete", False)], PAGE.hazel_completion_results(room))


if __name__ == "__main__":
    unittest.main()
