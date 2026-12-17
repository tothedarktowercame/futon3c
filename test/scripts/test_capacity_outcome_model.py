import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(__file__), "..", "..", "scripts"))
import capacity_outcome_model as model


class CapacityOutcomeModelTest(unittest.TestCase):
    def test_probabilities_partition_outcome_space(self):
        result = model.scenario()
        self.assertAlmostEqual(1.0, sum(result["probabilities"].values()))
        self.assertGreater(result["probabilities"]["mixed"], 0)

    def test_needs_and_holders_are_not_netted(self):
        result = model.scenario()
        self.assertEqual(len(model.HOLDERS), len(result["means"]))
        self.assertTrue(all(len(row) == len(model.NEEDS) for row in result["means"]))

    def test_high_coordination_can_overload_large_population(self):
        moderate = model.scenario(500, 50, "evidence", 35)
        saturated = model.scenario(500, 100, "evidence", 35)
        self.assertGreater(moderate["capacity"], saturated["capacity"])
        self.assertGreater(moderate["probabilities"]["bloom"],
                           saturated["probabilities"]["bloom"])

    def test_doom_diagnostics_partition_doom_without_changing_probability(self):
        result = model.scenario()
        diagnostics = result["doom_diagnostics"]
        cause_samples = sum(row["samples"]
                            for row in diagnostics["exclusive_causes"].values())
        self.assertEqual(diagnostics["doom_samples"], cause_samples)
        self.assertAlmostEqual(result["probabilities"]["doom"],
                               cause_samples / model.SAMPLES, places=4)
        self.assertAlmostEqual(1.0, sum(row["share_of_doom"]
                                        for row in diagnostics["exclusive_causes"].values()),
                               places=3)
        self.assertEqual("synthetic-classification-not-observed-harm",
                         diagnostics["standing"])

    def test_doom_diagnostics_name_each_critical_holder_need_boundary(self):
        crossings = model.scenario(500, 100, "baseline", 70)["doom_diagnostics"][
            "critical_boundary_crossings"]
        expected = {f"{holder}/{need}"
                    for holder in model.HOLDERS for need in model.NEEDS[:2]}
        self.assertEqual(expected, set(crossings))
        self.assertGreater(sum(crossings.values()), 0)

    def test_no_doom_has_zero_cause_shares_without_division_failure(self):
        result = model.scenario(25, 75, "stewarded", 0)
        diagnostics = result["doom_diagnostics"]
        self.assertEqual(0, diagnostics["doom_samples"])
        self.assertTrue(all(row["share_of_doom"] == 0.0
                            for row in diagnostics["exclusive_causes"].values()))

    def test_catalogue_is_finite_and_deterministic(self):
        first = model.scenario_catalogue()
        second = model.scenario_catalogue()
        expected = (len(model.POPULATIONS) * len(model.COORDINATION)
                    * len(model.TECHNOLOGIES) * len(model.SHOCKS))
        self.assertEqual(expected, len(first["rows"]))
        self.assertEqual(first, second)


if __name__ == "__main__":
    unittest.main()
