#!/usr/bin/env python3
"""Check the PUBLISHED Cascade Live page from outside its generator.

  cascade_live_verify.py [PAGE.html]     check, write PAGE's verdict file beside it, exit 1 on failure
  cascade_live_verify.py --selftest      damage a copy of the page six ways; every one must fail

Joe, 2026-11-30: "we have no guarantees *that the page itself* is working. Effectively the page
itself is our 'trimtab' and if we can't guarantee that it is working then there are no guarantees
at all."

The generator (cascade_live_page.py) checks its own model before it writes. That is the page
marking its own work. This program shares no code with the generator and never sees its model: it
reads the HTML a reader gets, and the files that HTML says it was read from, and decides again.
What it decides is written to <page>.verdict.json, which the page loads and shows; the page cannot
write that file. Three promises the page makes about itself are judged here:

  sources    "It says where everything came from."  Every state names the file it was read
             from, and every file the page lists is unchanged since the page was written
             (a changed file means the page is stale).
  checkable  "You can check it without us."  The page is one static file with no outside
             resources, so a saved copy is the whole page, and this program runs on a saved copy.
  outside    "It does not vouch for itself."  The structural claims hold on the published file
             (one entry, every card reachable from it, no dangling link, every card with an In
             and an Out, the index agreeing with the cards, top screens within their limits,
             quotations verbatim), and the page and its programs have been read by someone other
             than their author (~/storage/cascade-live/page-reviews.json).

This program was written by the page's author too. Until page-reviews.json records a read of it by
someone else, the third promise is reported as partly kept, never kept.
"""
import hashlib
import html
import json
import os
import re
import subprocess
import sys
import time

HOME = os.path.expanduser("~")
PAGE = "/var/www/zone.hyperreal.enterprises/wip/cascade-live.html"
REVIEWS = os.path.join(HOME, "storage/cascade-live/page-reviews.json")
TC_CACHE = os.path.join(HOME, "storage/cascade-live/tc-about")
REPO = os.path.join(HOME, "code/futon3c")
PROGRAMS = ["scripts/cascade_live_page.py", "scripts/futon_guide.py", "scripts/cascade_live_verify.py"]
ENTRY = "futon"
MAX_WORDS = 200
ID_PATTERN = re.compile(r"\b(?:R\d|B\d\d|K\d|WR-\d|G\d)")


def text_of(fragment):
    fragment = re.sub(r"<(script|style)\b.*?</\1>", " ", fragment, flags=re.S | re.I)
    return re.sub(r"\s+", " ", html.unescape(re.sub(r"<[^>]+>", " ", fragment))).strip()


def sha_file(path):
    h = hashlib.sha256()
    with open(os.path.expanduser(path), "rb") as f:
        for block in iter(lambda: f.read(1 << 20), b""):
            h.update(block)
    return h.hexdigest()


def cards_of(page):
    """{id: (links, in rows, out rows, marked gaps)} parsed from the article elements."""
    out = {}
    for m in re.finditer(r'<article class="card[^"]*" id="([^"]+)">(.*?)</article>', page, flags=re.S):
        body = m.group(2)
        ins = re.search(r"<b>In</b><ul>(.*?)</ul>", body, flags=re.S)
        outs = re.search(r"<b>Out</b><ul>(.*?)</ul>", body, flags=re.S)
        io = (ins.group(1) if ins else "") + (outs.group(1) if outs else "")
        out[m.group(1)] = (set(re.findall(r'href="#([^"]+)"', body)),
                           len(re.findall(r"<li", ins.group(1))) if ins else 0,
                           len(re.findall(r"<li", outs.group(1))) if outs else 0,
                           len(re.findall(r'<li class="gapmark"', io)))
    return out


def judge(page, check_files=True):
    """[(promise, name, ok, detail)] for one page text."""
    res = []

    def add(promise, name, fails):
        res.append((promise, name, not fails, "; ".join(fails[:4]) + (" (+%d more)" % (len(fails) - 4) if len(fails) > 4 else "")))

    cards = cards_of(page)
    ids = set(re.findall(r'\bid="([^"]+)"', page))

    # outside: structure
    seen, todo = set(), [ENTRY]
    while todo:
        c = todo.pop()
        if c in seen or c not in cards:
            continue
        seen.add(c)
        todo += list(cards[c][0])
    add("outside", "there is one entry card and every card is reachable from it",
        (["no entry card #%s" % ENTRY] if ENTRY not in cards else []) +
        ["%s is not reachable" % c for c in cards if c not in seen])
    add("outside", "no link on the page points at nothing",
        sorted({"#" + t for t in re.findall(r'href="#([^"]+)"', page) if t not in ids}))
    add("outside", "every card has an In and an Out",
        ["%s has no %s" % (c, side) for c, (_l, i, o, _g) in cards.items()
         for side, n in (("In", i), ("Out", o)) if n == 0] + (["no cards at all"] if not cards else []))
    index = re.search(r'<div class="gapindex".*?</div>\s*(?=<div class="detail")', page, flags=re.S)
    fails = []
    if not index:
        fails.append("no gap index")
    else:
        blocks = dict((k, len(re.findall(r"<tr><td>", b))) for k, b in
                      re.findall(r'<details id="gi-(\w+)">(.*?)</details>', index.group(0), flags=re.S))
        marked = sum(g for _l, _i, _o, g in cards.values())
        if blocks.get("io") != marked:
            fails.append("%d gaps marked on cards, %s listed in the index" % (marked, blocks.get("io")))
        head = re.search(r"<h2>To fill in: (\d+)</h2>", index.group(0))
        if not head or int(head.group(1)) != sum(blocks.values()):
            fails.append("the index heading says %s, its tables hold %d" % (head.group(1) if head else "nothing", sum(blocks.values())))
    add("outside", "the index of things to fill in agrees with the cards", fails)
    fails = []
    for key, body in re.findall(r'<section id="p-(\w+)">(.*?)</section>', page, flags=re.S):
        top = text_of(re.split(r'<div class="gapindex"|<div class="detail"', body)[0])
        n = len(re.findall(r"[A-Za-z][A-Za-z0-9'’-]*", top))
        if n > MAX_WORDS:
            fails.append("%s top screen is %d words" % (key, n))
        fails += ["%s top screen shows the id %s" % (key, i) for i in sorted(set(ID_PATTERN.findall(top)))]
    add("outside", "each top screen is at most %d words and shows no registry id" % MAX_WORDS,
        fails + ([] if "p-futon" in ids else ["no FUTON tab"]))
    fails = []
    tc = re.search(r'<section id="p-tc">(.*?)</section>', page, flags=re.S)
    if tc:
        source = ""
        for name in ("about", "home"):
            try:
                raw = open(os.path.join(TC_CACHE, "raw-%s.html" % name), encoding="utf-8", errors="replace").read()
            except OSError:
                continue
            source += " " + _norm(text_of(re.sub(r"<!--.*?-->", "", raw, flags=re.S)))
        fails = ["not on their pages: %r" % text_of(q)[:60] for q in re.findall(r"<q>(.*?)</q>", tc.group(1), flags=re.S)
                 if _norm(text_of(q)) not in source]
    add("outside", "every quoted Triangle Cubed sentence is on their pages word for word", fails)

    # sources
    fails = []
    for cls, title, label in re.findall(r'<span class="(state[^"]*)" title="([^"]*)">([^<]*)</span>', page):
        if "read from " not in title and label.strip() != "not yet measured":
            fails.append("state %r names no source" % label)
    add("sources", "every state label names the file it was read from, or says it is not measured", fails)
    rows = re.findall(r'<tr data-path="([^"]+)" data-sha="([^"]+)"', page)
    fails = [] if rows else ["the page lists no source files"]
    if check_files:
        for path, sha in rows:
            try:
                now = sha_file(html.unescape(path))
            except OSError:
                fails.append("%s is gone" % path)
                continue
            if now != sha:
                fails.append("%s has changed since the page was written" % os.path.basename(path))
    add("sources", "every file the page was read from is unchanged since it was written (else the page is stale)", fails)

    # checkable
    fails = ["outside resource: " + m[:60] for m in re.findall(r'<(?:script|img|iframe|link|audio|video|source)\b[^>]*\b(?:src|href)="[^"]*"', page)]
    fails += ["outside resource in a style: " + m[:60] for m in re.findall(r"url\([^)]*\)|@import[^;]*;", page)]
    add("checkable", "the page is one static file with no outside resources", fails)
    return res


def _norm(text):
    for a, b in (("’", "'"), ("‘", "'"), ("“", '"'), ("”", '"'), ("\xa0", " ")):
        text = text.replace(a, b)
    return re.sub(r"\s+", " ", text).strip()


def last_review():
    """(review row, commits to the page's programs since it) or (None, None)."""
    try:
        rows = json.load(open(REVIEWS, encoding="utf-8")).get("reviews") or []
    except (OSError, ValueError):
        return None, None
    if not rows:
        return None, None
    row = rows[-1]
    try:
        n = subprocess.run(["git", "-C", REPO, "rev-list", "--count", "%s..HEAD" % row["commit"], "--"] + PROGRAMS,
                           capture_output=True, text=True, timeout=20)
        return row, int(n.stdout.strip()) if n.returncode == 0 else None
    except (OSError, ValueError, subprocess.SubprocessError):
        return row, None


def verdict(page_path):
    page = open(page_path, encoding="utf-8").read()
    res = judge(page)
    build = re.search(r'data-build="([^"]+)"', page)
    promises = {}
    for key in ("sources", "checkable", "outside"):
        promises[key] = "kept" if all(ok for p, _n, ok, _d in res if p == key) else "broken"
    row, since = last_review()
    reviewed_verifier = bool(row) and any("cascade_live_verify" in (r.get("read") or "")
                                          for r in json.load(open(REVIEWS)).get("reviews", [])) if row else False
    if promises["outside"] == "kept" and (row is None or since or not reviewed_verifier):
        promises["outside"] = "partly"
    note = "never read by anyone but its author" if row is None else \
        "last read by someone other than its author: %s, at commit %s (%s)%s" % (
            row.get("by"), row.get("commit"), row.get("at"),
            "; %d commits to its programs since" % since if since else "" if since == 0 else "; commits since unknown")
    if not reviewed_verifier:
        note += "; this checking program has not been read by anyone but its author"
    return {"page": os.path.basename(page_path), "build": build.group(1) if build else None,
            "page_sha256": hashlib.sha256(page.encode("utf-8")).hexdigest(),
            "checked_at": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()), "checked_epoch": int(time.time()),
            "checker": "futon3c/scripts/cascade_live_verify.py",
            "promises": promises, "outside_read": note,
            "checks": [{"promise": p, "check": n, "ok": ok, "detail": d} for p, n, ok, d in res]}


def selftest(page_path):
    """Damage the page six ways; each must fail the check named for it."""
    page = open(page_path, encoding="utf-8").read()
    first = re.search(r'<article class="card[^"]*" id="(part-[^"]+)">.*?</article>', page, flags=re.S)
    damaged = [
        ("a card removed (links to it dangle)", page.replace(first.group(0), "", 1), "no link on the page points at nothing"),
        ("a card nothing links to", page.replace("</article>", '</article><article class="card k-part" id="orphan"><b>In</b><ul><li>x</li></ul><b>Out</b><ul><li>x</li></ul></article>', 1), "there is one entry card and every card is reachable from it"),
        ("a card with an empty In", re.sub(r"<b>In</b><ul>.*?</ul>", "<b>In</b><ul></ul>", page, count=1, flags=re.S), "every card has an In and an Out"),
        ("a gap marked on a card but not indexed", re.sub(r"(<b>Out</b><ul>)", r'\1<li class="gapmark">[gap: unlisted]</li>', page, count=1), "the index of things to fill in agrees with the cards"),
        ("an outside resource", page.replace("</main>", '<img src="https://example.org/x.png"></main>', 1), "the page is one static file with no outside resources"),
        ("a top screen padded past its limit", page.replace('<section id="p-futon">', '<section id="p-futon"><p>' + "word " * 210 + "</p>", 1), "each top screen is at most %d words and shows no registry id" % MAX_WORDS),
        ("a source file recorded with another content hash", re.sub(r'(<tr data-path="[^"]+" data-sha=")[0-9a-f]{8}', r"\g<1>00000000", page, count=1), "every file the page was read from is unchanged since it was written (else the page is stale)"),
        ("a state with no source", page.replace("</main>", '<span class="state" title="">Working</span></main>', 1), "every state label names the file it was read from, or says it is not measured"),
    ]
    missed = 0
    for what, text, check in damaged:
        hit = [r for r in judge(text) if r[1] == check and not r[2]]
        print("%s  %s -> %s" % ("refused" if hit else "MISSED ", what, hit[0][3][:90] if hit else "the check passed"))
        missed += not hit
    return missed


def main(argv):
    if len(argv) > 1 and argv[1] == "--selftest":
        return 1 if selftest(argv[2] if len(argv) > 2 else PAGE) else 0
    page_path = argv[1] if len(argv) > 1 else PAGE
    v = verdict(page_path)
    out = re.sub(r"\.html$", "", page_path) + ".verdict.json"
    tmp = out + ".tmp"
    with open(tmp, "w", encoding="utf-8") as f:
        json.dump(v, f, indent=1)
    os.replace(tmp, out)
    for c in v["checks"]:
        print("%-4s [%s] %s%s" % ("ok" if c["ok"] else "FAIL", c["promise"], c["check"], "" if c["ok"] else ": " + c["detail"]))
    print("promises: " + ", ".join("%s %s" % kv for kv in v["promises"].items()))
    print(v["outside_read"])
    print("wrote " + out)
    return 0 if all(c["ok"] for c in v["checks"]) else 1


if __name__ == "__main__":
    sys.exit(main(sys.argv))
