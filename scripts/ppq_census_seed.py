#!/usr/bin/env python3
"""Refill ppq from an end-of-cycle render (Joe 2026-12-20: the queue should refill itself).

Reads the frozen-checker rows (<phase>/<page>/rows-r1.json) of every page of a full pass, counts
each hole form (outcome | kind | role) by pages and places, and writes <phase>/census/census.tsv
plus one places file per form.  With --apply it then:
  - updates the counts of forms that already have a ready or held item;
  - adds an item for every form with at least min_child_places places that has no open item
    (a form whose earlier item is done gets a new item tagged with this cycle's printer commit);
  - packs the smaller forms into bundles of at most 5, as the seats' own splits do;
  - releases held items that were waiting on a render, current-base records or a library rebuild.
Without --apply it prints what it would do.
"""
import argparse, collections, importlib.util, json, re
from pathlib import Path

spec = importlib.util.spec_from_file_location("ppq", Path(__file__).resolve().parent / "ppq.py")
ppq = importlib.util.module_from_spec(spec); spec.loader.exec_module(ppq)

WAITING_ON_RENDER = re.compile(
    r"current[- ]base|batch render|end-of-cycle|current records|re-?render|robformat|library|retained rows",
    re.I)
OPEN = ("ready", "held", "running")


def census(phase):
    places, pages = collections.Counter(), collections.defaultdict(set)
    where = collections.defaultdict(list)
    scored = 0
    for f in sorted(phase.glob("*/rows-r1.json")):
        page = f.parent.name
        scored += 1
        for r in json.loads(f.read_text()):
            if not r["outcome_id"].startswith("H_"):
                continue
            form = f"{r['outcome_id']} | {r.get('kind') or '-'} | {r.get('role') or '-'}"
            places[form] += 1
            pages[form].add(page)
            where[form].append((page, r.get("node") or "", r.get("head") or ""))
    return scored, places, pages, where


def write_census(phase, places, pages, where):
    out = phase / "census"
    (out / "f").mkdir(parents=True, exist_ok=True)
    rows = sorted(places, key=lambda k: (-len(pages[k]), -places[k]))
    with (out / "census.tsv").open("w") as fh:
        fh.write("rank\tform\tpages\tplaces\tplaces_file\n")
        for n, form in enumerate(rows, 1):
            pf = out / "f" / (ppq.item_id(form) + ".tsv")
            pf.write_text("page\tnode\thead\n" + "".join(f"{p}\t{nd}\t{h}\n" for p, nd, h in where[form]))
            fh.write(f"{n}\t{form}\t{len(pages[form])}\t{places[form]}\t{pf}\n")
    return rows


def plan(db, rows, places, pages, tag, min_places):
    items = db.execute("select * from items where parent is null").fetchall()
    by_form = collections.defaultdict(list)
    for it in items:
        by_form[it["form"].removesuffix(f" (after {tag})")].append(it)
    update, add, small = [], [], []
    for rank, form in enumerate(rows, 1):
        mine = by_form.get(form, [])
        opened = [it for it in mine if it["state"] in OPEN]
        if opened:
            update.extend((it, form, rank) for it in opened if it["state"] != "running")
            continue
        if mine and all(it["outcome"] == "false-positive" for it in mine):
            continue  # a seat already showed the checker is wrong here; the frozen checker is not maintained
        prior = "".join(f"\nEarlier item {it['id']} ({it['outcome'] or it['state']}): {(it['evidence'] or '')[:400]}"
                        for it in mine)
        entry = (form if not mine else f"{form} (after {tag})", form, rank,
                 (f"Places of this form left after the {tag} render." + prior) if mine else None)
        (add if places[form] >= min_places else small).append(entry)
    release = [it for it in db.execute("select * from items where state='held'")
               if WAITING_ON_RENDER.search(it["evidence"] or "")
               and "is working this type" not in (it["evidence"] or "")]
    return update, add, small, release


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    ap.add_argument("phase", type=Path, help="pass directory with <page>/rows-r1.json")
    ap.add_argument("--tag", required=True, help="printer commit of this pass, e.g. 2ff6d4155")
    ap.add_argument("--db", type=Path, default=None)
    ap.add_argument("--apply", action="store_true")
    a = ap.parse_args(argv)
    db = ppq.connect(a.db)
    scored, places, pages, where = census(a.phase)
    rows = write_census(a.phase, places, pages, where)
    min_places = int(ppq.cfg(db, "min_child_places"))
    update, add, small, release = plan(db, rows, places, pages, a.tag, min_places)
    pf = lambda form: str(a.phase / "census" / "f" / (ppq.item_id(form) + ".tsv"))
    print(f"{scored} pages scored; {sum(places.values())} holes in {len(places)} forms")
    print(f"update {len(update)} open items; add {len(add)} items; bundle {len(small)} small forms; "
          f"release {len(release)} held items")
    if not a.apply:
        for form, base, rank, _ in add[:20]:
            print(f"  add  r{rank} p={len(pages[base])} n={places[base]}  {form}")
        for it in release:
            print(f"  release {it['id']}  {it['form'][:70]}")
        return 0
    for it, form, rank in update:
        db.execute("update items set pages=?, places=?, rank=?, board_page=?, updated_at=? where id=?",
                   (len(pages[form]), places[form], rank, pf(form), ppq.now(), it["id"]))
    for form, base, rank, prior in add:
        ppq.add_item(db, form, "hole", len(pages[base]), places[base], rank, pf(base), selector=prior)
    ids = [ppq.add_item(db, form, "hole", len(pages[base]), places[base], rank, pf(base), selector=prior)
           for form, base, rank, prior in small]
    for n in range(0, len(ids), 5):
        ppq.bundle(db, ids[n:n + 5])
    for it in release:
        db.execute("update items set state='ready', attempts=0, evidence=?, updated_at=? where id=?",
                   (f"released after the {a.tag} render; held because: {it['evidence']}"[:4000],
                    ppq.now(), it["id"]))
    db.commit()
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
