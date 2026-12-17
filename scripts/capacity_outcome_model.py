#!/usr/bin/env python3
"""Synthetic prior-predictive outcome space for the Capacity Herd essay.

This is a teaching model, not an empirical estimate.  It keeps Max-Neef needs
and holder strata separate, uses collective capacity as the intermediate
carrier, and classifies bloom, mixed, and doom independently.
"""

import hashlib
import math
import random


NEEDS = ("subsistence", "protection", "affection", "understanding", "participation",
         "leisure", "creation", "identity", "freedom")
HOLDERS = ("participants", "collective", "ecosystem")
POPULATIONS = (25, 100, 250, 500)
COORDINATION = (0, 25, 50, 75, 100)
SHOCKS = (0, 35, 70)
TARGETS = (50, 70, 85, 95)
TECHNOLOGIES = {
    "baseline": {"label": "No FUTON support", "capability": 0.00, "maintenance": 0.00,
                 "uncertainty": 0.00},
    "trace": {"label": "Traceable handoffs · B11", "capability": 0.035, "maintenance": 0.01,
              "uncertainty": -0.02},
    "evidence": {"label": "Trace + public evidence · B11/B16", "capability": 0.055,
                 "maintenance": 0.025, "uncertainty": -0.04},
    "stewarded": {"label": "Trace + evidence + funded care", "capability": 0.075,
                  "maintenance": 0.075, "uncertainty": -0.05},
}

NEED_OFFSETS = (-0.08, -0.06, 0.015, 0.025, -0.005, -0.025, 0.035, 0.0, -0.015)
HOLDER_OFFSETS = (0.025, 0.0, -0.055)
SAMPLES = 160
CRITICAL_FLOOR = 0.16
MAINTENANCE_FLOOR = 0.18
BLOOM_FLOOR = 0.34
BLOOM_MAINTENANCE = 0.42


def _clamp(value):
    return max(0.0, min(1.0, value))


def _seed(*parts):
    digest = hashlib.sha256("|".join(map(str, parts)).encode()).digest()
    return int.from_bytes(digest[:8], "big")


def scenario(population=100, coordination=50, technology="evidence", shock=35):
    """Return a deterministic distribution summary for one declared scenario."""
    if population not in POPULATIONS or coordination not in COORDINATION:
        raise ValueError("scenario controls must be members of the declared finite grid")
    if technology not in TECHNOLOGIES or shock not in SHOCKS:
        raise ValueError("unknown technology or shock setting")
    tech = TECHNOLOGIES[technology]
    c = coordination / 100.0
    pop_load = math.log(population / 25.0, 20.0)
    shock_load = shock / 100.0
    # Coordination initially pools capacity, then incurs overload.  The
    # overload grows with population, so "more coordination" is not a theorem.
    coordination_effect = 0.34 * c - (0.22 + 0.26 * pop_load) * c * c
    scale_effect = 0.035 * math.log(population / 25.0 + 1.0, 2.0)
    capacity = _clamp(0.49 + coordination_effect + scale_effect + tech["capability"]
                      + tech["maintenance"] - 0.23 * shock_load)
    spread = max(0.055, 0.13 + 0.055 * pop_load + tech["uncertainty"] + 0.08 * shock_load)
    rng = random.Random(_seed(population, coordination, technology, shock, "capacity-herd-v1"))
    matrices = []
    floor_values = []
    states = {"bloom": 0, "mixed": 0, "doom": 0}
    doom_causes = {"critical-need-only": 0, "maintenance-only": 0, "compound": 0}
    critical_crossings = {
        f"{holder}/{need}": 0
        for holder in HOLDERS for need in NEEDS[:2]
    }
    for _ in range(SAMPLES):
        common = rng.gauss(0, spread * 0.55)
        matrix = []
        for hi, holder in enumerate(HOLDERS):
            row = []
            for ni, need in enumerate(NEEDS):
                local = rng.gauss(0, spread)
                value = _clamp(capacity + HOLDER_OFFSETS[hi] + NEED_OFFSETS[ni] + common + local)
                row.append(value)
            matrix.append(row)
        matrices.append(matrix)
        floor = min(value for row in matrix for value in row)
        floor_values.append(floor)
        maintenance = _clamp(capacity + tech["maintenance"] - 0.16 * shock_load
                             + rng.gauss(0, spread * 0.7))
        critical_cells = [(hi, ni, matrix[hi][ni])
                          for hi in range(len(HOLDERS)) for ni in range(2)]
        critical_failed = any(value < CRITICAL_FLOOR
                              for _, _, value in critical_cells)
        maintenance_failed = maintenance < MAINTENANCE_FLOOR
        if critical_failed or maintenance_failed:
            states["doom"] += 1
            if critical_failed and maintenance_failed:
                doom_causes["compound"] += 1
            elif critical_failed:
                doom_causes["critical-need-only"] += 1
            else:
                doom_causes["maintenance-only"] += 1
            for hi, ni, value in critical_cells:
                if value < CRITICAL_FLOOR:
                    critical_crossings[f"{HOLDERS[hi]}/{NEEDS[ni]}"] += 1
        elif floor >= BLOOM_FLOOR and maintenance >= BLOOM_MAINTENANCE:
            states["bloom"] += 1
        else:
            states["mixed"] += 1
    means = [[round(sum(m[h][n] for m in matrices) / SAMPLES, 3)
              for n in range(len(NEEDS))] for h in range(len(HOLDERS))]
    bins = [0] * 10
    for value in floor_values:
        bins[min(9, int(value * 10))] += 1
    doom_total = states["doom"]
    return {
        "population": population, "coordination": coordination, "technology": technology,
        "shock": shock, "capacity": round(capacity, 3), "means": means,
        "floor_histogram": bins,
        "probabilities": {key: round(states[key] / SAMPLES, 4)
                          for key in ("bloom", "mixed", "doom")},
        "doom_diagnostics": {
            "standing": "synthetic-classification-not-observed-harm",
            "thresholds": {"critical-need": CRITICAL_FLOOR,
                           "maintenance": MAINTENANCE_FLOOR},
            "doom_samples": doom_total,
            "exclusive_causes": {
                key: {"samples": count,
                      "probability": round(count / SAMPLES, 4),
                      "share_of_doom": round(count / doom_total, 4)
                      if doom_total else 0.0}
                for key, count in doom_causes.items()
            },
            "critical_boundary_crossings": critical_crossings,
        },
    }


def scenario_catalogue():
    """Enumerate the complete UI grid; JavaScript selects but does not model."""
    rows = {}
    for population in POPULATIONS:
        for coordination in COORDINATION:
            for technology in TECHNOLOGIES:
                for shock in SHOCKS:
                    key = f"{population}|{coordination}|{technology}|{shock}"
                    rows[key] = scenario(population, coordination, technology, shock)
    return {
        "schema": "capacity-herd-outcome-space/v1",
        "standing": "synthetic-prior-predictive",
        "needs": NEEDS, "holders": HOLDERS, "targets": TARGETS,
        "technologies": {key: value["label"] for key, value in TECHNOLOGIES.items()},
        "rows": rows,
    }
