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
import argparse, collections, json, os, re, sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parent))
import ppq  # noqa: E402

OUT = Path.home() / "storage/paperprinter-queue/gapmarks"
MARK = re.compile(r"\\grammargap\{([^{}]*)\}\{((?:[^{}]|\{[^{}]*\})*)\}")
NAME = re.compile(r"\b(?:[A-Z_][\w']*\.)+[\w'.]+|\b[a-z]\w*_[\w'.]+")


BUNDLE = 10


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
            err = r.get("proof_error")
            if err not in (None, "", "None") or not proof:
                # A proof that does not print hides its gap marks, so count it as a place of its
                # own, keyed on the error and the function it was raised in.
                where = r.get("proof_error_where") or ""
                where = where[0] if isinstance(where, list) and where else str(where)
                fn = where.split()[-1] if where.split() else "?"
                msg = str(r.get("proof_error_message") or "")[:160]
                places[f"UNPRINTED: {err or 'no proof'} in {fn}"].append((page, decl, msg, where[:160]))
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
    db = ppq.connect(a.db) if a.db else ppq.connect()
    # A pass renders only affected pages. Link the others' records from the newest earlier render
    # that has them, so their marks are counted (and the next pass finds a complete render).
    have = {f.name for f in render.glob("*.records.jsonl")}
    prevs = sorted((d for d in render.parent.glob("render-*") if d.is_dir() and d != render
                    and d.stat().st_mtime < render.stat().st_mtime), key=lambda d: -d.stat().st_mtime)
    prev = next((d for d in prevs if len(list(d.glob("*.records.jsonl"))) >= len(have)), None)
    if prev and not a.dry:
        for f in prev.glob("*.records.jsonl"):
            if not (render / f.name).exists():
                os.link(f, render / f.name)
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
    print(f"{total} gap marks and unprinted proofs in {len(places)} causes; {len(big)} items, {len(small)} causes bundled")
    for k, v in sorted(big.items(), key=lambda kv: -len(kv[1])):
        print(f"  {len(v):5d} p={len({x[0] for x in v}):3d}  {k}")
    if a.dry:
        return 0

    def sel(k, v):
        if k.startswith("UNPRINTED"):
            return (f"Proofs that do not print in render {render}: the walk raised, so the reader sees no "
                    f"proof. Cause: {k}. Places file {files[k]} lists page, declaration, error message and "
                    f"where it was raised. Find why it raises and fix the producer so the proof prints; do "
                    f"not catch the error to hide it, and do not put placeholder text in place of the proof (a record with proof_error set counts as unprinted whatever its proof field says). Check one listed page renders the proof, and report "
                    f"its gap marks." + prior(k))
        return (f"Printed gap marks in render {render} (printer output a reader sees). Cause: {k}. "
                f"Places file {files[k]} lists page, declaration, reason and the text before each mark. "
                f"Fix the producer so these marks print a reason instead; the item is done when they no "
                f"longer print. Do not edit the checker." + prior(k))

    def prior(k):
        # Earlier items on the same cause: the seat extends their fix instead of rediscovering it.
        rows = db.execute("select id, commit_sha, evidence from items where state='done' and "
                          "(form=? or substr(form,1,?)=? or parent in (select id from items where "
                          "form=? or substr(form,1,?)=?)) order by updated_at desc limit 5",
                          (k, len(k) + 2, k + " [", k, len(k) + 2, k + " [")).fetchall()
        rows = [r for r in rows if r["commit_sha"] or r["evidence"]]
        if not rows:
            return ""
        return (" Earlier items on this cause (extend their fix; the marks listed are what it did not "
                "reach): " + "; ".join(f"{r['id']} {r['commit_sha'] or '-'}: {(r['evidence'] or '')[:160]}"
                                       for r in rows) + ".")

    def upsert(form, npages, nplaces, selector, board=None):
        # A cause recurs across renders; its done item keeps the plain form's id (insert-or-ignore
        # would silently drop the new round), so each round's item carries the render in its form.
        it = db.execute("select * from items where (form=? or substr(form,1,?)=?) and "
                        "state in ('ready','held','running')", (form, len(form) + 2, form + " [")).fetchone()
        if it:
            db.execute("update items set pages=?, places=?, rank=0, selector=?, board_page=?, updated_at=? where id=?",
                       (npages, nplaces, selector, board, ppq.now(), it["id"]))
            return it["id"], "update"
        return ppq.add_item(db, f"{form} [{render.name}]", "gapmark", npages, nplaces, 0, board,
                            selector=selector), "add"

    for k, v in big.items():
        print(*upsert(k, len({x[0] for x in v}), len(v), sel(k, v), str(files[k])))
    # Small causes: one bundle per rule, at most BUNDLE causes each (Joe 2026-12-21: a seat fixes
    # several unlike causes together; one item per tiny cause wastes dispatches).
    byrule = collections.defaultdict(list)
    for k, v in sorted(small.items(), key=lambda kv: -len(kv[1])):
        byrule[k.split(":")[0]].append((k, v))
    for rule, kvs in sorted(byrule.items()):
        for j in range(0, len(kvs), BUNDLE):
            chunk = kvs[j:j + BUNDLE]
            n = sum(len(v) for _, v in chunk)
            pages = {x[0] for _, v in chunk for x in v}
            text = (f"Bundle of small printed-gap-mark causes ({rule}) in render {render}: " +
                    "; ".join(f"{k} ({len(v)}, places {files[k]})" for k, v in chunk) +
                    ". Fix the producer so these marks print a reason; do not edit the checker.")
            form = f"{rule} bundle {j // BUNDLE + 1}: small causes"
            print(*upsert(form, len(pages), n, text, str(outdir)))
    db.commit()
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
