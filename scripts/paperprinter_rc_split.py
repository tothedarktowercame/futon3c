#!/usr/bin/env python3
"""Split rule-check records across workers without serializing one-module pages."""

import collections
import json
from pathlib import Path
import sys


def split_lines(lines, requested):
    by_module = collections.OrderedDict()
    for line in lines:
        if line.strip():
            by_module.setdefault(json.loads(line).get("module", ""), []).append(line)
    workers = max(1, min(requested, sum(len(group) for group in by_module.values()) or 1))
    if len(by_module) == 1 and workers > 1:
        records = next(iter(by_module.values()))
        size, extra = divmod(len(records), workers)
        shards = []
        start = 0
        for index in range(workers):
            end = start + size + (index < extra)
            shards.append(records[start:end])
            start = end
        return [shard for shard in shards if shard]
    workers = min(workers, len(by_module)) or 1
    loads = [0] * workers
    shards = [[] for _ in range(workers)]
    for _module, records in sorted(by_module.items(), key=lambda item: -len(item[1])):
        index = loads.index(min(loads))
        shards[index].extend(records)
        loads[index] += len(records)
    return shards


def main(argv):
    if len(argv) != 4:
        raise SystemExit("paperprinter_rc_split.py SRC OUTDIR WORKERS")
    source, outdir, workers = Path(argv[1]), Path(argv[2]), max(1, int(argv[3]))
    shards = split_lines(source.read_text().splitlines(keepends=True), workers)
    outdir.mkdir(parents=True, exist_ok=True)
    for index, lines in enumerate(shards):
        (outdir / f"shard-{index:02d}.jsonl").write_text("".join(lines))
    print(len(shards))


if __name__ == "__main__":
    main(sys.argv)
