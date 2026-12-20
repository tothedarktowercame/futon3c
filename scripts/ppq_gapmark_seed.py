#!/usr/bin/env python3
"""Seed ppq with items keyed on the PRINTED gap marks (\\grammargap{rule}{reason}) of a render.

Joe 2026-12-20: the target is the gap marks a reader sees on the page (4,506 at 9140c54a8),
not the checker census (138,687 rows). These items go to the front of the queue (rank 0);
census items follow at rank >= 1.

One item per (rule, reason) cause, with lemma names in the reason replaced by NAME so that
"theorem argument Eq.mpr has no reading" and "... congrArg ..." are one cause. Causes with
fewer than --min places are bundled into one item. Re-running updates the counts of open
items of the same form, adds new causes, and closes nothing (a cause that no longer prints
simply stops being refilled).

Usage: ppq_gapmark_seed.py RENDER_DIR [--min 10] [--dry]
"""
import argparse, collections, json, re, sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parent))
import ppq  # noqa: E402

OUT = Path.home() / "storage/paperprinter-queue/gapmarks"
MARK = re.compile(r"\\grammargap\{([^{}]*)\}\{((?:[^{}]|\{[^{}]*\})*)\}")
NAME = re.compile(r"\b(?:[A-Z_][\w']*\.)+[\w'.]+|\b[a-z]\w*_[\w'.]+")


def cause(rule, reason):
    reason = re.sub(r"\b(theorem argument|theorem|lemma) \S+ has no reading", r"\1 NAME has no reading", reason)
    return f"GAP {rule}: " + re.sub(r"\s+", " ", NAME.sub("NAME", reason)).strip()


def scan(render):
    places = collections.defaultdict(list)
    for rec in sorted(Path(render).glob("*.records.jsonl")):
        page = rec.name.split(".")[0]
        for line in rec.read_text().splitlines():
            if not line.strip():
                continue
            r = json.loads(line)
            proof = r.get("proof") or ""
            decl = r.get("declaration") or r.get("name") or ""
            for m in MARK.finditer(proof):
                ctx = proof[max(0, m.start() - 160):m.end()].replace("\n", " ").replace("\t", " ")
                places[cause(m.group(1), m.group(2))].append((page, decl, m.group(2), ctx))
    return places


def main(argv=None):
    ap = argparse.ArgumentParser()
    ap.add_argument("render")
    ap.add_argument("--min", type=int, default=10)
    ap.add_argument("--dry", action="store_true")
    ap.add_argument("--db", default=None)
    a = ap.parse_args(argv)
    render = Path(a.render)
    places = scan(render)
    total = sum(map(len, places.values()))
    outdir = OUT / render.name
    outdir.mkdir(parents=True, exist_ok=True)
    big = {k: v for k, v in places.items() if len(v) >= a.min}
    small = {k: v for k, v in places.items() if len(v) < a.min}
    files = {}
    for i, (k, v) in enumerate(sorted(places.items(), key=lambda kv: -len(kv[1]))):
        f = outdir / f"c{i:03d}.tsv"
        with f.open("w") as fh:
            fh.write(f"# {k}\npage\tdeclaration\treason\tcontext\n")
            fh.writelines("\t".join(x) + "\n" for x in v)
        files[k] = f
    print(f"{total} gap marks in {len(places)} causes; {len(big)} items, {len(small)} causes bundled")
    for k, v in sorted(big.items(), key=lambda kv: -len(kv[1])):
        print(f"  {len(v):5d} p={len({x[0] for x in v}):3d}  {k}")
    if a.dry:
        return 0
    db = ppq.connect(a.db) if a.db else ppq.connect()

    def sel(k, v):
        return (f"Printed gap marks in render {render} (printer output a reader sees). Cause: {k}. "
                f"Places file {files[k]} lists page, declaration, reason and the text before each mark. "
                f"Fix the producer so these marks print a reason instead; the item is done when they no "
                f"longer print. Do not edit the checker.")

    def upsert(form, npages, nplaces, selector, board=None):
        it = db.execute("select * from items where form=? and state in ('ready','held','running')",
                        (form,)).fetchone()
        if it:
            db.execute("update items set pages=?, places=?, rank=0, selector=?, board_page=?, updated_at=? where id=?",
                       (npages, nplaces, selector, board, ppq.now(), it["id"]))
            return it["id"], "update"
        return ppq.add_item(db, form, "gapmark", npages, nplaces, 0, board, selector=selector), "add"

    for k, v in big.items():
        print(*upsert(k, len({x[0] for x in v}), len(v), sel(k, v), str(files[k])))
    if small:
        n = sum(map(len, small.values()))
        pages = {x[0] for v in small.values() for x in v}
        text = ("Bundle of small printed-gap-mark causes in render " + str(render) + ": " +
                "; ".join(f"{k} ({len(v)}, places {files[k]})" for k, v in small.items()) +
                ". Fix the producer so these marks print a reason; do not edit the checker.")
        print(*upsert("GAP bundle: small causes", len(pages), n, text, str(outdir)))
    db.commit()
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
