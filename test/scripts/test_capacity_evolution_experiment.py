import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(__file__), "..", "..", "scripts"))
import capacity_evolution_experiment as evolution


class CapacityEvolutionExperimentTest(unittest.TestCase):
    def test_experiment_is_deterministic_and_probabilities_partition(self):
        first = evolution.experiment(4, 3)
        second = evolution.experiment(4, 3)
        self.assertEqual(first, second)
        for run in first["runs"].values():
            for generation in run["history"]:
                for candidate in generation["selected"]:
                    self.assertAlmostEqual(1.0, sum(candidate["probabilities"].values()),
                                           places=3)

    def test_mutation_changes_one_construction_coordinate_only(self):
        genome = {"technology": "evidence", "coordination": 50}
        for neighbour in evolution.mutations(genome):
            differences = sum(neighbour[key] != genome[key] for key in genome)
            self.assertEqual(1, differences)
            self.assertEqual(set(genome), set(neighbour))

    def test_environment_does_not_evolve_shock_or_population(self):
        run = evolution.evolve("federated-network", 4, 3)
        self.assertEqual(["population", "shock", "population-kind"],
                         run["fixed-environment-fields"])
        self.assertTrue(all(set(candidate["genome"]) == {"technology", "coordination"}
                            for generation in run["history"]
                            for candidate in generation["selected"]))

    def test_user_contributor_relation_is_an_explicit_missing_model(self):
        run = evolution.evolve("working-collective", 2, 2)
        port = run["population-composition-port"]
        self.assertEqual("missing-model", port["status"])
        self.assertIn("user/contributor", port["required-relation"])
        self.assertIn("no user/contributor distinction", port["effect"])

    def test_several_environments_can_select_different_constructions(self):
        runs = evolution.experiment(5, 1)["runs"]
        finalists = {name: run["history"][-1]["selected"][0]["genome/id"]
                     for name, run in runs.items()}
        self.assertGreater(len(set(finalists.values())), 1)

    def test_invalid_evolution_request_refuses(self):
        with self.assertRaises(ValueError):
            evolution.evolve("imaginary-population")
        with self.assertRaises(ValueError):
            evolution.evolve("small-pilot", generations=0)


if __name__ == "__main__":
    unittest.main()
