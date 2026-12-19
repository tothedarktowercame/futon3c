#!/usr/bin/env python3
"""Publish a ppq batch render as browsable printer pages, zero-gap pages first.

Reads <render>/<page>.records.jsonl (render-page.sh output), counts printed gap marks
(\\grammargap) per page and compares with the archive run R5-2c375a1. Writes one HTML
reading copy per page and an index to <public>/<label>/. Incremental: a page is converted
again only when its records change. This is a browsing copy of the printer's output, not an
aligned or reviewed release; the reviewed corpus stays at paperprinter-aligned/current/.
"""

import argparse
import hashlib
import html
import json
import sys
from datetime import datetime, timezone
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import paperprinter_browse  # noqa: E402

LEAN = "https://github.com/tothedarktowercame/apm-lean/blob/bcdbf5832090f525d3ee89d45bca72c64024d09e/problems/{p}/lean/Main.lean"
BASE = Path.home() / "storage/paperprinter-corpus/runs/R5-2c375a1/rows"
PUBLIC = Path("/var/www/zone.hyperreal.enterprises/wip/paperprinter-aligned/ppq")
CONVERTER = Path.home() / ".local/bin/latexml_oxide"


def marks(path):
    """(gap marks, records, records with a proof error) for one records.jsonl."""
    gaps = recs = errs = 0
    for line in path.read_text().splitlines():
        if not line.strip():
            continue
        r = json.loads(line)
        recs += 1
        gaps += (r.get("proof") or "").count("\\grammargap{")
        errs += bool(r.get("error") or r.get("proof_error") or r.get("walk_exhausted") or not (r.get("proof") or "").strip())
    return gaps, recs, errs


def publish(render, label, public=PUBLIC, base=BASE):
    out = public / label
    (out / "pages").mkdir(parents=True, exist_ok=True)
    state_path = out / "state.json"
    state = json.loads(state_path.read_text()) if state_path.exists() else {}
    rows = []
    for rec in sorted(render.glob("*.records.jsonl")):
        page = rec.name.split(".")[0]
        digest = hashlib.sha256(rec.read_bytes()).hexdigest()
        gaps, recs, errs = marks(rec)
        if recs == 0:
            continue
        b = base / rec.name
        before = marks(b)[0] if b.exists() else None
        html_ok = state.get(page, {}).get("sha") == digest and (out / "pages" / f"{page}.html").exists()
        if not html_ok:
            try:
                doc, _ = paperprinter_browse.machine(page, rec, LEAN.format(p=page), CONVERTER)
                (out / "pages" / f"{page}.html").write_text(doc)
                html_ok = True
            except Exception as exc:  # a page that will not convert is listed, not fatal
                print(f"{page}: {exc}", file=sys.stderr)
        state[page] = {"sha": digest if html_ok else None, "gaps": gaps, "before": before,
                       "records": recs, "errors": errs}
        rows.append((page, gaps, before, recs, errs, html_ok))
    state_path.write_text(json.dumps(state, indent=1))
    zero = [r for r in rows if r[1] == 0 and r[4] == 0]
    new_zero = [r for r in zero if r[2] not in (0, None)]
    rows.sort(key=lambda r: (r[1] != 0 or r[4] != 0, not (r[2] not in (0, None) and r[1] == 0), r[1], r[0]))

    def cell(r):
        page, gaps, before, recs, errs, ok = r
        name = f'<a href="pages/{page}.html">{page}</a>' if ok else page
        tag = " <b>new</b>" if r in new_zero else ""
        cur = public.parent / "current"
        aligned = next((f'<a href="../../current/{d}/{page}.html">{label}</a>'
                        for d, label in (("pages", "aligned"), ("browse", "earlier view"))
                        if (cur / d / f"{page}.html").exists()), "")
        return (f"<tr><td>{name}{tag}</td><td>{gaps}</td><td>{'' if before is None else before}</td>"
                f"<td>{recs}</td><td>{errs or ''}</td><td>{aligned}</td></tr>")
    stamp = datetime.now(timezone.utc).strftime("%Y-%m-%d %H:%M UTC")
    index = (f'<!doctype html><meta charset="utf-8"><title>PaperPrinter batch render {html.escape(label)}</title>'
             f'<style>body{{font-family:sans-serif;margin:2em}}td,th{{padding:2px 10px;text-align:left}}'
             f'tr:nth-child(even){{background:#f4f4f4}}</style>'
             f'<h1>PaperPrinter batch render {html.escape(label)}</h1>'
             f'<p>Updated {stamp}. Printer output at the repair-queue integration head, rendered page by page; '
             f'{len(rows)} pages so far. <b>{len(zero)} pages print no gap mark</b>, {len(new_zero)} of them '
             f'had gap marks in the archive run R5-2c375a1 (marked <b>new</b>). Gap marks are the printer\'s own '
             f'<code>[gap …]</code> notes; a page with none can still have defects a reader would catch. '
             f'This is a browsing copy, not a reviewed release: <a href="../../current/">aligned proofs</a> · '
             f'<a href="../../../paperprinter-board/ppq.html">repair queue</a>.</p>'
             f'<table><tr><th>page</th><th>gap marks now</th><th>in R5</th><th>records</th>'
             f'<th>records not printed</th><th></th></tr>{"".join(cell(r) for r in rows)}</table>')
    tmp = out / "index.html.tmp"
    tmp.write_text(index)
    tmp.replace(out / "index.html")
    return len(rows), len(zero), len(new_zero)


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("render", type=Path)
    ap.add_argument("label")
    a = ap.parse_args(argv)
    n, z, nz = publish(a.render, a.label)
    print(f"{n} pages, {z} with no gap mark, {nz} newly so")


if __name__ == "__main__":
    main()
