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

    def test_catalogue_is_finite_and_deterministic(self):
        first = model.scenario_catalogue()
        second = model.scenario_catalogue()
        expected = (len(model.POPULATIONS) * len(model.COORDINATION)
                    * len(model.TECHNOLOGIES) * len(model.SHOCKS))
        self.assertEqual(expected, len(first["rows"]))
        self.assertEqual(first, second)


if __name__ == "__main__":
    unittest.main()
