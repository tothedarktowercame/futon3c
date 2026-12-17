#!/usr/bin/env python3
"""Deterministic evolutionary exploration of synthetic FUTON constructions.

This explores the declared capacity-outcome model; it does not estimate an
empirical population, optimise social value, or prove that a build is good.
"""

import argparse
import json

import capacity_outcome_model as outcome


SCHEMA = "capacity-herd-evolution/v0"
TECHNOLOGY_ORDER = tuple(outcome.TECHNOLOGIES)
ENVIRONMENTS = {
    "small-pilot": {"population": 25, "shock": 35,
                    "population-kind": "users-and-contributors-unresolved"},
    "working-collective": {"population": 100, "shock": 35,
                           "population-kind": "users-and-contributors-unresolved"},
    "federated-network": {"population": 500, "shock": 35,
                          "population-kind": "users-and-contributors-unresolved"},
}
SEEDS = (
    {"technology": "baseline", "coordination": 0},
    {"technology": "trace", "coordination": 50},
    {"technology": "evidence", "coordination": 50},
)


def genome_id(genome):
    """Return a stable identity for one construction genome."""
    return f"{genome['technology']}@coord-{genome['coordination']}"


def evaluate(genome, environment):
    """Evaluate GENOME under fixed ENVIRONMENT assumptions."""
    result = outcome.scenario(environment["population"], genome["coordination"],
                              genome["technology"], environment["shock"])
    return {
        "genome/id": genome_id(genome),
        "genome": dict(genome),
        "probabilities": result["probabilities"],
        "capacity": result["capacity"],
        "doom-diagnostics": result["doom_diagnostics"],
    }


def selection_key(candidate):
    """Declared lexicographic exploration order, not a social-value score."""
    probabilities = candidate["probabilities"]
    genome = candidate["genome"]
    return (-probabilities["bloom"], probabilities["doom"],
            probabilities["mixed"], TECHNOLOGY_ORDER.index(genome["technology"]),
            genome["coordination"])


def mutations(genome):
    """Return all one-coordinate construction neighbours deterministically."""
    neighbours = []
    coordination_index = outcome.COORDINATION.index(genome["coordination"])
    technology_index = TECHNOLOGY_ORDER.index(genome["technology"])
    for offset in (-1, 1):
        index = coordination_index + offset
        if 0 <= index < len(outcome.COORDINATION):
            neighbours.append({"technology": genome["technology"],
                               "coordination": outcome.COORDINATION[index]})
        index = technology_index + offset
        if 0 <= index < len(TECHNOLOGY_ORDER):
            neighbours.append({"technology": TECHNOLOGY_ORDER[index],
                               "coordination": genome["coordination"]})
    return sorted(neighbours, key=genome_id)


def evolve(environment_id, generations=5, survivors=4):
    """Evolve construction candidates in one fixed named environment."""
    if environment_id not in ENVIRONMENTS:
        raise ValueError(f"unknown environment: {environment_id}")
    if generations < 1 or survivors < 1:
        raise ValueError("generations and survivors must be positive")
    environment = ENVIRONMENTS[environment_id]
    population = {genome_id(genome): dict(genome) for genome in SEEDS}
    history = []
    previous_ids = set()
    for generation in range(generations):
        evaluated = sorted((evaluate(genome, environment)
                            for genome in population.values()), key=selection_key)
        selected = evaluated[:survivors]
        history.append({
            "generation": generation,
            "candidates": len(evaluated),
            "selected": [dict(candidate,
                              **{"lineage/new?": candidate["genome/id"] not in previous_ids})
                         for candidate in selected],
        })
        previous_ids = set(population)
        next_population = {candidate["genome/id"]: candidate["genome"]
                           for candidate in selected}
        for candidate in selected:
            for neighbour in mutations(candidate["genome"]):
                next_population[genome_id(neighbour)] = neighbour
        population = next_population
    return {
        "schema": SCHEMA,
        "standing": "synthetic-evolutionary-exploration-not-forecast",
        "environment/id": environment_id,
        "environment": dict(environment),
        "population-composition-port": {
            "status": "missing-model",
            "required-relation": "user/contributor composition -> outcome parameters",
            "effect": "no user/contributor distinction changes fitness in v0",
        },
        "selection": {
            "kind": "lexicographic-exploration-order-not-social-value-score",
            "order": ["higher synthetic bloom", "lower synthetic doom",
                      "lower mixed", "stable construction id"],
        },
        "mutation-operators": ["adjacent coordination", "adjacent technology"],
        "fixed-environment-fields": ["population", "shock", "population-kind"],
        "history": history,
    }


def experiment(generations=5, survivors=4):
    """Run the same evolutionary process across all declared environments."""
    return {
        "schema": SCHEMA,
        "standing": "synthetic-evolutionary-exploration-not-forecast",
        "runs": {name: evolve(name, generations, survivors)
                 for name in ENVIRONMENTS},
    }


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--generations", type=int, default=5)
    parser.add_argument("--survivors", type=int, default=4)
    args = parser.parse_args()
    print(json.dumps(experiment(args.generations, args.survivors),
                     sort_keys=True, indent=2))


if __name__ == "__main__":
    main()
