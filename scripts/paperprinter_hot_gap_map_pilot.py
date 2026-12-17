#!/usr/bin/env python3
"""Emit and measure a reversible neutral-proof sample for hot gap mapping."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import resource
import tempfile
import time
import tracemalloc

SCHEMA = "paperprinter-hot-gap-map-pilot/v1"


def sha256(path):
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for chunk in iter(lambda: stream.read(1024 * 1024), b""):
            digest.update(chunk)
    return digest.hexdigest()


def atomic_json(path, value):
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile("w", dir=path.parent, prefix=".hot-gap-map.", delete=False) as stream:
        json.dump(value, stream, indent=2, sort_keys=True); stream.write("\n")
        stream.flush(); os.fchmod(stream.fileno(), 0o644); os.fsync(stream.fileno())
        temporary = Path(stream.name)
    os.replace(temporary, path)


def run(pages, output, olean_root, surface_root, memory_ceiling_mib):
    from mfuton.lean.entity_surface.nodes.base.lean_expr_loader import load_const_surface
    from mfuton.lean.native.cli.emit_project_surface import emit_one

    tracemalloc.start(); started = time.monotonic(); held = []; measurements = []
    for page in pages:
        module = f"problems.{page}.lean.Main"
        olean = olean_root / Path(*module.split(".")).with_suffix(".olean")
        if not olean.is_file():
            raise RuntimeError(f"hot-map/missing-olean:{page}:{olean}")
        tick = time.monotonic()
        surface = emit_one(module, str(olean), surface_root,
                           with_facts=False, with_entries=False)
        infos = load_const_surface(surface); held.extend(infos)
        current, peak = tracemalloc.get_traced_memory()
        rss_mib = resource.getrusage(resource.RUSAGE_SELF).ru_maxrss / 1024
        measurements.append({"page": page, "declarations": len(infos),
                             "surface_path": str(surface), "surface_sha256": sha256(surface),
                             "surface_bytes": surface.stat().st_size,
                             "elapsed_seconds": round(time.monotonic() - tick, 4),
                             "traced_current_mib": round(current / 2**20, 3),
                             "traced_peak_mib": round(peak / 2**20, 3),
                             "process_peak_rss_mib": round(rss_mib, 3)})
        if rss_mib > memory_ceiling_mib:
            raise RuntimeError(f"hot-map/memory-ceiling:{rss_mib:.1f}>{memory_ceiling_mib}")
    current, peak = tracemalloc.get_traced_memory()
    receipt = {"schema": SCHEMA, "status": "capacity-measured",
               "family": "marker-converse-and-disposition", "pages": list(pages),
               "aggregate_core_ceiling": 13, "worker_core_use": 1,
               "memory_ceiling_mib": memory_ceiling_mib,
               "declarations_retained": len(held), "measurements": measurements,
               "elapsed_seconds": round(time.monotonic() - started, 4),
               "traced_current_mib": round(current / 2**20, 3),
               "traced_peak_mib": round(peak / 2**20, 3),
               "next_gate": "propose reversible rule; cold/hot equivalence on pilot pages"}
    atomic_json(output, receipt)
    return receipt


def main(argv=None):
    parser = argparse.ArgumentParser()
    parser.add_argument("pages", nargs="*", default=["a03J01", "a01A05", "a92J01"])
    parser.add_argument("--output", type=Path, default=Path(
        "/home/joe/storage/paperprinter-aligned/campaign/hot-gap-map-pilot/state.json"))
    parser.add_argument("--surface-root", type=Path, default=Path(
        "/home/joe/storage/paperprinter-aligned/campaign/hot-gap-map-pilot/surface"))
    parser.add_argument("--olean-root", type=Path, default=Path(
        "/home/joe/worktrees/apm-lean/codex25-all-proofs-build/.lake/build/lib/lean"))
    parser.add_argument("--memory-ceiling-mib", type=int, default=8192)
    args = parser.parse_args(argv)
    print(json.dumps(run(args.pages, args.output, args.olean_root, args.surface_root,
                         args.memory_ceiling_mib), sort_keys=True))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
