#!/usr/bin/env python3
"""Fold a ppq batch render into the aligned-proof corpus page, so progress shows in one place.

The release at paperprinter-aligned/current/ is plain HTML. This makes a new release beside it
(hard links to the base release's pages, so it costs no space), adds the batch render's printer
output under printer/, and adds a column "Gaps now" to the index: the printed gap marks
(\\grammargap) per page at the render's producer commit, linked to that page, with the archive
run R5-2c375a1's count beside it. A summary line reports how far the render has got. Then
current/ is pointed at the new release. Incremental: a page is converted again only when its
records change; rerun while the render is in progress to keep the page current.
"""

import argparse
import hashlib
import html
import json
import tempfile
import os
import re
import subprocess
import sys
from datetime import datetime, timezone
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import paperprinter_browse  # noqa: E402

ROOT = Path("/var/www/zone.hyperreal.enterprises/wip/paperprinter-aligned")
BASE_RELEASE = "20261217T182250Z-ca817d947f0947bf"
R5 = Path.home() / "storage/paperprinter-corpus/runs/R5-2c375a1/rows"
STATE = Path.home() / "storage/paperprinter-queue/publish"
LEAN = "https://github.com/tothedarktowercame/apm-lean/blob/ee7cb625228cac8fde018ce9ceed3db2b9a9c06b/problems/{p}/lean/Main.lean"
CONVERTER = Path.home() / ".local/bin/latexml_oxide"
APM = "https://github.com/tothedarktowercame/apm-lean/blob/ee7cb625228cac8fde018ce9ceed3db2b9a9c06b/problems/{p}/problem.tex"
SUBJECTS = {"a": "Real and complex analysis", "b": "Algebra", "m": "Applied mathematics", "t": "Topology"}
SESSIONS = {"J": "January", "A": "August"}
PUBLIC = "public1"  # marks a printed page whose header has been rewritten for readers


def exam(page):
    """(subject, exam label, sort key) from an apm-lean problem id: subject letter, year, session, number
    (apm-lean README: t00J02 is topology, 2000, January exam, problem 2)."""
    m = re.fullmatch(r"([abmt])(\d\d|unk)([AJ]?)(\d\d)", page)
    if not m:
        return "Other", page, (9999, "", page)
    subj, yy, sess, num = m.groups()
    if yy == "unk":
        return SUBJECTS[subj], f"exam date not recorded, problem {int(num)}", (9999, "", page)
    year = (1900 if int(yy) >= 50 else 2000) + int(yy)
    return SUBJECTS[subj], f"{SESSIONS.get(sess, '')} {year}, problem {int(num)}".strip(), (year, sess, page)


def public_page(doc, page):
    """Rewrite the working header of a printed page (written for the repair queue) for a public reader."""
    if f'data-public="{PUBLIC}"' in doc:
        return doc
    subject, when, _ = exam(page)
    note = (f'Problem {page}: {subject.lower()}, {when}, from the University of Texas at Austin '
            'mathematics preliminary examinations. This proof was written automatically by PaperPrinter from '
            'the Lean proof in <a href="https://github.com/tothedarktowercame/apm-lean">apm-lean</a>. '
            'No person has checked it; compare it with the Lean source before relying on it. '
            'The small bracketed labels name the grammar rule that wrote each sentence. '
            f'<a href="{APM.format(p=page)}">Problem statement</a> (LaTeX).')
    doc = re.sub(r"<title>[^<]*</title>", f"<title>{page}: printed proof</title>", doc, count=1)
    doc = re.sub(r'<header><a href="[^"]*">Back to the page index</a><h1>[^<]*</h1><p>.*?</p>',
                 lambda m: (f'<header data-public="{PUBLIC}"><a href="../index.html#{page}">All problems</a>'
                            f'<h1>{page}: printed proof</h1><p>{note}</p>'), doc, count=1, flags=re.S)
    return doc.replace("Open pinned Lean source", "Lean source", 1)


def marks(path):
    """(gap marks, records, records not printed) for one records.jsonl."""
    gaps = recs = errs = 0
    for line in path.read_text().splitlines():
        if not line.strip():
            continue
        r = json.loads(line)
        recs += 1
        gaps += (r.get("proof") or "").count("\\grammargap{")
        errs += bool(r.get("error") or r.get("proof_error") or r.get("walk_exhausted")
                     or (not (r.get("proof") or "").strip() and r.get("proof_walk_nodes") != 1))
        # an anchor declaration proved by a single term (e.g. True) has nothing to print
    return gaps, recs, errs


def with_grammar(rec):
    """A copy of the records whose proofs carry, before each printed sentence, the grammar production
    that wrote it (the steps.layouts spans), as the aligned pages do. Gap marks name grammar rules,
    so a reader sees both in the same terms (Joe 2026-12-21). The original records are not changed."""
    out = Path(tempfile.mkdtemp(prefix="ppq-grammar-")) / rec.name
    lines = []
    for line in rec.read_text().splitlines():
        if not line.strip():
            continue
        r = json.loads(line)
        proof = r.get("proof") or ""
        layouts = ((r.get("steps") or {}).get("layouts") or [[]])[0]
        starts = sorted({(x[3][0], x[0]) for x in layouts
                         if len(x) > 3 and isinstance(x[3], list) and x[0] not in ("silent",)}, reverse=True)
        for at, prod in starts:
            if 0 <= at <= len(proof):
                proof = proof[:at] + "\\textsf{\\scriptsize [" + prod.replace("_", " ") + "]} " + proof[at:]
        r["proof"] = proof
        lines.append(json.dumps(r))
    out.write_text("\n".join(lines) + "\n")
    return out


def convert(render, release, label):
    """Convert new or changed pages; return {page: row} for every rendered page."""
    STATE.mkdir(parents=True, exist_ok=True)
    state_path = STATE / f"{label}.json"
    state = json.loads(state_path.read_text()) if state_path.exists() else {}
    out = release / "printer"
    out.mkdir(exist_ok=True)
    for rec in sorted(render.glob("*.records.jsonl")):
        page = rec.name.split(".")[0]
        digest = hashlib.sha256(rec.read_bytes()).hexdigest() + "+grammar1"  # bump to reconvert all pages
        if state.get(page, {}).get("sha") == digest and (out / f"{page}.html").exists():
            continue
        gaps, recs, errs = marks(rec)
        if recs == 0:
            continue
        ok = False
        try:
            doc, _ = paperprinter_browse.machine(page, with_grammar(rec), LEAN.format(p=page), CONVERTER)
            write_new(out / f"{page}.html", public_page(doc, page))
            ok = True
        except Exception as exc:  # listed without a link, not fatal
            print(f"{page}: {exc}", file=sys.stderr)
        before = marks(R5 / rec.name)[0] if (R5 / rec.name).exists() else None
        state[page] = {"sha": digest, "gaps": gaps, "records": recs, "not_printed": errs,
                       "r5": before, "html": ok}
    state_path.write_text(json.dumps(state, indent=1))
    return state


def write_new(path, text):
    """Write through a new inode: release files are hard links into older releases."""
    tmp = path.with_suffix(".tmp")
    tmp.write_text(text)
    tmp.replace(path)


def publicise(release):
    """Give every printed page in the release the public header (pages converted before it existed)."""
    for f in sorted((release / "printer").glob("*.html")):
        doc = f.read_text()
        new = public_page(doc, f.stem)
        if new != doc:
            write_new(f, new)


def index(base_html, state, label, total):
    rendered = len(state)
    zero = sum(1 for s in state.values() if s["gaps"] == 0 and not s["not_printed"])
    was_zero = sum(1 for s in state.values() if s["r5"] == 0)
    newly = sum(1 for s in state.values() if s["gaps"] == 0 and not s["not_printed"] and s["r5"])
    both = [v for v in state.values() if v["r5"] is not None]
    gaps_now = sum(v["gaps"] for v in both)
    gaps_r5 = sum(v["r5"] for v in both)
    rose = sorted(p for p, v in state.items() if v["r5"] is not None and v["gaps"] > v["r5"])
    fell = sum(1 for v in both if v["gaps"] < v["r5"])
    stamp = datetime.now(timezone.utc).strftime("%Y-%m-%d %H:%M UTC")
    summary = (f'<p class="summary" id="batch-render">Batch render at printer commit <code>{label}</code>, '
               f'{stamp}: <b>{rendered} of {total} pages rendered</b>'
               f'{" (still rendering; this page updates every few minutes)" if rendered < total else ""}. '
               f'{zero} print no gap mark ({newly} of them had gap marks in the archive run R5, '
               f'where {was_zero} of these pages had none). On the {len(both)} rendered pages that R5 also printed, '
               f'gap marks went from {gaps_r5} to {gaps_now}: {fell} pages fell, {len(rose)} rose'
               f'{" (" + ", ".join(rose) + ")" if rose else ""}; '
               f'{rendered - len(both)} pages have no R5 count to compare. The <b>Gaps now</b> column links each rendered page to '
               f'its new printer output; a page with no gap mark can still have defects a reader would '
               f'catch. <a href="../../paperprinter-board/ppq.html">Repair queue progress</a>.</p>')
    t = base_html.replace('<div class="controls">', summary + '<div class="controls">', 1)
    t = t.replace('<th>Next step</th>',
                  '<th aria-sort="none"><button type="button" data-sort="now">Gaps now '
                  f'<small>({html.escape(label)})</small></button></th><th>Next step</th>', 1)
    t = t.replace('<option value="defects-zero">',
                  '<option value="now-zero">No gap mark now</option>'
                  '<option value="now-positive">Gap marks now</option>'
                  '<option value="now-missing">Not rendered yet</option><option value="defects-zero">', 1)

    def row(m):
        tr = m.group(0)
        page = re.search(r'data-page="([^"]+)"', tr).group(1)
        s = state.get(page)
        if s is None:
            now, cell = "", '<td class="metric unavailable">rendering…</td>'
        else:
            now = "" if s["not_printed"] and s["gaps"] == 0 else str(s["gaps"])
            shown = f'<a href="printer/{page}.html">{s["gaps"]}</a>' if s["html"] else str(s["gaps"])
            cls = "metric zero" if s["gaps"] == 0 and not s["not_printed"] else "metric"
            extra = f' <small>(R5 {s["r5"]})</small>' if s["r5"] is not None else ""
            miss = f' <small>{s["not_printed"]} of {s["records"]} not printed</small>' if s["not_printed"] else ""
            cell = f'<td class="{cls}">{shown}{extra}{miss}</td>'
        tr = tr.replace(' data-action=', f' data-now="{now}" data-action=', 1)
        cells = tr.rsplit("<td>", 1)  # the last cell is "Next step"
        return cells[0] + cell + "<td>" + cells[1]
    return re.sub(r'<tr data-status=.*?</tr>', row, t, flags=re.S)


def summary_page(state, label, aligned=frozenset()):
    """The public index: what the pages are, then every problem by subject and exam."""
    stamp = datetime.now(timezone.utc).strftime("%Y-%m-%d")
    clean = lambda s: s["gaps"] == 0 and not s["not_printed"]
    marks_left = sum(s["gaps"] for s in state.values())
    unprinted = sum(s["not_printed"] for s in state.values())
    if marks_left or unprinted:
        status = (f"{sum(1 for s in state.values() if clean(s))} of {len(state)} printed proofs are complete. "
                  f"The others have {marks_left} places where the printer could not write a step"
                  f"{f' and {unprinted} proofs that did not print' if unprinted else ''}; these are noted below.")
    else:
        status = (f"All {len(state)} proofs printed in full: there is no step the printer could not "
                  "write.")
    groups = {}
    for p, s in state.items():
        subject, when, key = exam(p)
        groups.setdefault(subject, []).append((key, p, when, s))
    order = [v for v in SUBJECTS.values() if v in groups] + sorted(set(groups) - set(SUBJECTS.values()))
    sections, contents = [], []
    for subject in order:
        rows = []
        for _, p, when, s in sorted(groups[subject]):
            link = f'<a href="printer/{p}.html">{p}</a>' if s["html"] else p
            note = []
            if s["gaps"]:
                note.append(f'{s["gaps"]} unwritten step{"s" if s["gaps"] != 1 else ""}')
            if s["not_printed"]:
                note.append(f'{s["not_printed"]} of {s["records"]} proofs not printed')
            rows.append(f'<tr id="{p}"><td>{link}</td><td>{html.escape(when)}</td>'
                        f'<td><a href="{APM.format(p=p)}">Statement</a></td>'
                        f'<td><a href="{LEAN.format(p=p)}">Lean</a></td>'
                        f'<td>{f"<a href=pages/{p}.html>Aligned</a>" if p in aligned else ""}</td>'
                        f'<td>{"; ".join(note)}</td></tr>')
        anchor = re.sub(r"[^a-z]+", "-", subject.lower()).strip("-")
        contents.append(f'<a href="#{anchor}">{html.escape(subject)}</a> ({len(rows)})')
        sections.append(f'<h2 id="{anchor}">{html.escape(subject)} ({len(rows)})</h2>'
                        '<table><thead><tr><th>Problem</th><th>Exam</th><th>Statement</th><th>Lean proof</th>'
                        '<th>Aligned</th><th></th></tr></thead><tbody>' + "".join(rows) + '</tbody></table>')
    return f"""<!doctype html><html lang="en"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1"><title>PaperPrinter: prelim problems from Lean, printed as prose</title>
<style>body{{font:16px/1.45 system-ui;max-width:900px;margin:1.5rem auto;padding:0 1rem;color:#192635}}
table{{border-collapse:collapse;width:100%;margin-bottom:1.5rem}}td,th{{text-align:left;padding:.25rem .5rem;border-bottom:1px solid #dce4ed}}
th{{font-weight:600;color:#3a4a5c}}small,.meta{{color:#506074}}tr:target td{{background:#fff6d6}}</style>
</head><body>
<h1>Prelim problems from Lean, printed as prose</h1>
<p>These are written proofs of {len(state)} problems from the University of Texas at Austin mathematics
preliminary examinations (1990s to 2003). Each problem was first proved in Lean 4 with Mathlib, in the
<a href="https://github.com/tothedarktowercame/apm-lean">apm-lean</a> project. PaperPrinter then
read each Lean proof and wrote it out as a proof in ordinary mathematical prose.</p>
<p>{status} The proofs are machine-written and nobody has checked them by hand, so they can still
contain mistakes or awkward steps; the Lean source is the authority.</p>
<p>{" · ".join(contents)}</p>
{chr(10).join(sections)}
<p><small>Problem ids give subject, year, exam and number: <code>t00J02</code> is topology, January 2000,
problem 2. "Statement" links the problem as set (LaTeX). "Aligned" opens an earlier printing set beside
the Lean proof line by line, with a reader's notes; {len(aligned)} problems have one, and its wording may
differ from the current printing. Problem statements are copyright The University of Texas at Austin and are
used with permission.</small></p>
<p class="meta"><small>Printer commit <code>{html.escape(label)}</code>, printed {stamp}.</small></p>
</body></html>
"""


def publish(render, label, root=ROOT, base=BASE_RELEASE):
    base_dir = root / "releases" / base
    release = root / "releases" / f"{base}-ppq-{label}"
    if not release.exists():
        subprocess.run(["cp", "-al", str(base_dir), str(release)], check=True)
        (release / "index.html").unlink()  # hard link to the base; replaced below, never edited in place
    state = convert(render, release, label)
    publicise(release)
    total = len(re.findall(r'<tr data-status=', (base_dir / "index.html").read_text()))
    page = index((base_dir / "index.html").read_text(), state, label, total)
    (release / "index-full.html").write_text(page)  # the full historical table, kept for agents
    tmp = release / "index.html.tmp"
    aligned = {f.stem for f in (release / "pages").glob("*.html")}
    tmp.write_text(summary_page(state, label, aligned))
    tmp.replace(release / "index.html")
    link = root / "current.tmp"
    if link.is_symlink() or link.exists():
        link.unlink()
    os.symlink(f"releases/{release.name}", link)
    os.replace(link, root / "current")
    return len(state), total


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("render", type=Path)
    ap.add_argument("label")
    a = ap.parse_args(argv)
    n, total = publish(a.render, a.label)
    print(f"{n} of {total} pages rendered and published in current/")


if __name__ == "__main__":
    main()
