#!/usr/bin/env python3
"""The public guide to the FUTON stack: three tabs, one laptop screen each.

  futon_guide.py            run the checks, then write the page
  futon_guide.py --check    run the checks and the bad cases, write nothing
  futon_guide.py --text TAB print one tab's top screen as plain text (wm | futon | tc)

Joe, 2026-11-30: a guide that is "immediately understandable ... aligned with AIF ... skimmed
quickly, but explored slowly"; public-facing, for a reader who knows neither FUTON nor active
inference; three tabs (War Machine, FUTON, Triangle Cubed (use case)); the Triangle Cubed tab is a
draft: Triangle Cubed plans to adopt FUTON and has not yet. Design:
~/notes/claude-27/guide-design/PROPOSAL-2.md. This is slice 1: the top screens only. The detail
stays on pipeline-pattern-cascade.html for now and the links below point into it.

The page is static and self-contained. The tabs are radio buttons and CSS, so with JavaScript off
the FUTON tab shows and the others still open.

What is typed here and what is read:
  - The sentences are typed (TABS below).
  - Every state label is read at generation time (State objects carry their source); a state
    that cannot be read prints "not yet measured".
  - The number of benefits is read from relation.json.
  - Every quoted Triangle Cubed sentence is checked verbatim against a cached copy of
    trianglecubed.co (fetched once into ~/storage/cascade-live/tc-about/, comments stripped).

The generator refuses to publish when a check fails, and before publishing it constructs one bad
page per check and refuses if any bad page gets through.
"""
import html
import json
import os
import re
import sys
import time
import urllib.request

HOME = os.path.expanduser("~")
OUT = os.environ.get("FUTON_GUIDE_OUT", "/var/www/zone.hyperreal.enterprises/wip/futon-guide.html")
DETAIL = os.environ.get("FUTON_GUIDE_DETAIL",
                        "/var/www/zone.hyperreal.enterprises/wip/pipeline-pattern-cascade.html")
DETAIL_HREF = "pipeline-pattern-cascade.html"
GRAMMAR = os.path.join(HOME, "storage/cascade-live/work-grammar")
STAGES_EDN = os.path.join(HOME, "code/p4ng/empirics-futon/control-stages.edn")
TC_CACHE = os.path.join(HOME, "storage/cascade-live/tc-about")
TC_PAGES = {"about": "https://trianglecubed.co/about", "home": "https://trianglecubed.co/"}
MAX_WORDS = 200
NOT_MEASURED = "not yet measured"

#: Ids of the registries (harness boxes, benefits, capabilities, rulings, gaps). None may show on
#: a top screen: a public reader has no key to them.
ID_PATTERN = re.compile(r"\b(?:R\d|B\d\d|K\d|WR-\d|G\d)")


# ---------------------------------------------------------------------------------------------
# States: read, never typed.

class State:
    """A state label together with where it was read from. `render` accepts nothing else."""

    def __init__(self, label, source, count=""):
        self.label, self.source, self.count = label, source, count


def _read_json(path):
    try:
        with open(path, encoding="utf-8") as f:
            return json.load(f)
    except (OSError, ValueError):
        return None


def stage_nodes():
    """{(stage, band): [node, ...]} from control-stages.edn (one map per line, generated)."""
    out = {}
    try:
        text = open(STAGES_EDN, encoding="utf-8").read()
    except OSError:
        return out
    for m in re.finditer(r'\{:node "([^"]+)" :stage "([^"]+)" :band :(\w+)', text):
        out.setdefault((m.group(2), m.group(3)), []).append(m.group(1))
    return out


def rollup(nodes, boxes, source):
    """Working when every part is realised, Not yet when none is started, otherwise Partly."""
    if not nodes or not isinstance(boxes, dict):
        return State(NOT_MEASURED, None)
    marks = [(boxes.get(n) or {}).get("status") for n in nodes]
    if any(m not in ("R", "P", "-") for m in marks):
        return State(NOT_MEASURED, None)
    running = marks.count("R")
    if running == len(marks):
        word = "Working"
    elif all(m == "-" for m in marks):
        word = "Not yet"
    else:
        word = "Partly"
    return State(word, source, "%d of %d parts working" % (running, len(marks)))


def futon_states():
    """One state per loop stage, and one for the assurance band, from harness-map.json: that file
    maps the harness boxes to our own process (people and agents working on FUTON), which is what
    the FUTON tab describes."""
    path = os.path.join(GRAMMAR, "harness-map.json")
    boxes = (_read_json(path) or {}).get("boxes")
    nodes = stage_nodes()
    out = {}
    for stage in ("PERCEIVE", "BELIEVE", "EVALUATE", "SELECT", "ACT"):
        out[stage] = rollup(nodes.get((stage, "loop")), boxes, path)
    band = [n for (stage, b), ns in nodes.items() if b == "assurance" for n in ns]
    # SCAN is the one part the harness figure adds that control-stages.edn does not place; the
    # page gives it a card under the assurance band, so the band's count includes it. (Found by
    # cascade_live_verify.py's recount: the band said 2 of 6 over a card listing 7 parts.)
    if "SCAN" in (boxes or {}) and "SCAN" not in band:
        band.append("SCAN")
    out["assurance"] = rollup(band, boxes, path)
    return out


def tc_states():
    """Per benefit: whether its link to Triangle Cubed rests on their site's words or on our
    reading (aif3-placement.json :basis)."""
    path = os.path.join(GRAMMAR, "aif3-placement.json")
    benefits = (_read_json(path) or {}).get("benefits") or {}
    words = {"site": "their site", "guess": "our reading"}
    return {k: State(words[v.get("basis")], path) if v.get("basis") in words
            else State(NOT_MEASURED, None) for k, v in benefits.items()}


def benefit_count():
    nodes = (_read_json(os.path.join(GRAMMAR, "relation.json")) or {}).get("nodes") or {}
    n = sum(1 for k in nodes if str(k).startswith("benefit:"))
    return n or None


# ---------------------------------------------------------------------------------------------
# Triangle Cubed's own words.

def visible_text(page):
    """The text a reader sees: comments, scripts and styles removed (a plain tag strip leaks
    commented-out text), typographic quotes and spaces normalised."""
    page = re.sub(r"<!--.*?-->", "", page, flags=re.S)
    page = re.sub(r"<(script|style|noscript|template)\b.*?</\1>", "", page, flags=re.S | re.I)
    return normalise(html.unescape(re.sub(r"<[^>]+>", " ", page)))


def normalise(text):
    for a, b in (("’", "'"), ("‘", "'"), ("“", '"'), ("”", '"'), ("\xa0", " ")):
        text = text.replace(a, b)
    return re.sub(r"\s+", " ", text).strip()


def tc_text():
    """Cached visible text of Triangle Cubed's pages; fetched once."""
    os.makedirs(TC_CACHE, exist_ok=True)
    parts = []
    for name, url in TC_PAGES.items():
        raw = os.path.join(TC_CACHE, "raw-%s.html" % name)
        if not os.path.exists(raw):
            req = urllib.request.Request(url, headers={"User-Agent": "Mozilla/5.0 (compatible; page-reader)"})
            with urllib.request.urlopen(req, timeout=30) as r, open(raw, "wb") as f:
                f.write(r.read())
        text = visible_text(open(raw, encoding="utf-8", errors="replace").read())
        with open(os.path.join(TC_CACHE, "visible-%s.txt" % name), "w", encoding="utf-8") as f:
            f.write(text + "\n")
        parts.append(text)
    return " ".join(parts)


# ---------------------------------------------------------------------------------------------
# The three top screens.  Text items: ("h", heading) ("label", small label) ("p", paragraph)
# ("steps", [(verb, sentence, State or None), ...]) ("promises", [(name, sentence, State or None)])
# ("links", [(text, target)]) ("note", text).  A target is "#id" on the detail page, a full URL,
# or None for "(coming)".  ("quote", text) inside a sentence is written as {q:...} and must be
# Triangle Cubed's words verbatim.

def tabs():
    fs, ts, n = futon_states(), tc_states(), benefit_count()
    benefits = "%d named benefits" % n if n else "its named benefits"
    return [
        # Joe, 2026-11-30: the War Machine tab "should *start with* the Deleuze quote and perhaps
        # some explanation of why he chose that name, the fact that it has nothing to do with
        # 'war'". The heading is the epigraph of war-room/wr-0 as that file gives it. "does not
        # necessarily have war as its object" is A Thousand Plateaus, plateau 12, Proposition IX
        # (Massumi's translation).
        {"key": "wm", "tab": "War Machine", "where": "a component of FUTON", "body": [
            ("h", "\u201cWe want a war-machine that would not recreate a State apparatus.\u201d "
                  "Gilles Deleuze"),
            ("label", "Why the name"),
            ("p", "Nothing here is about war. Deleuze and Guattari call a \u201cwar machine\u201d "
                  "any way of organising that stays outside the state's chain of command; it "
                  "\u201cdoes not necessarily have war as its object\u201d. We mean it in "
                  "that sense: organised, not an authority."),
            ("label", "What it is"),
            ("p", "The War Machine is the part of FUTON that runs the loop unattended. "
                  "It recommends what to do next; when armed, it acts. It decides "
                  "what the coding agents are asked and checks the result."),
            ("label", "One cycle"),
            ("steps", [
                ("Notice.", "It reads the work's state.", None),
                ("Keep an account.", "It updates what it believes.", None),
                ("Weigh.", "It scores the candidate actions.", None),
                ("Choose.", "It picks one, records why, and checks it may act.", None),
                ("Act.", "It writes a real file or test, then looks at what changed.", None)]),
            ("statenote", "Step states:", State(NOT_MEASURED, None)),
            ("label", "Three promises"),
            ("promises", [
                ("Open model.", "Its parts and connections are published and being checked "
                                "in a proof assistant.", None),
                ("A way out.", "Unarmed, it only recommends.", None),
                ("No marking its own work.", "Its own report is never evidence that work was "
                                             "done.", None)]),
            ("links", [("The parts", "#harness-thick"), ("The paper", "plop-2026-revised.html")])]},
        {"key": "futon", "tab": "FUTON",
         "where": "contains the War Machine \u00b7 Triangle Cubed plans to adopt it", "body": [
            ("h", "Work with AI agents that leaves a record, and cannot mark its own homework."),
            ("label", "What it is"),
            ("p", "FUTON is an open-source system for long-running work with AI agents. Every request, hand-off "
                  "and result is recorded, so credit and the next decision rest on what happened, "
                  "not on anyone's say-so, its own included. It is unfinished; "
                  "this page shows where."),
            ("label", "One loop, five steps"),
            ("steps", [
                ("Notice.", "It reads its own records.",
                 fs["PERCEIVE"]),
                ("Keep an account.", "It holds one description of itself, open to query.",
                 fs["BELIEVE"]),
                ("Weigh.", "It scores possible work against %s." % benefits, fs["EVALUATE"]),
                ("Choose.", "It picks the next work, or declines.", fs["SELECT"]),
                ("Act.", "People and agents do the work; the result is recorded.",
                 fs["ACT"])]),
            ("p", "The loop follows a theory called active inference: whatever keeps going does so "
                  "by predicting, acting and correcting."),
            ("label", "Three promises"),
            ("promises", [
                ("Open model.", "You can read what it believes and why it chose.", None),
                ("A way out.", "The code is open source; the records are yours to take.", None),
                ("No marking its own work.", "Nothing counts as done until something outside "
                                             "says so.", None)]),
            ("links", [("Why these three", "#futon-one-pattern"), ("How each step works", "#harness-thick"),
                       ("What is not built", None)])]},
        # Joe, 2026-11-30: futon7 (the boundary layer) "is kind of a stand-in or emulator for the
        # Triangle Cubed layer ... TC is an 'implementation' of futon7"; an adopter "may or may not
        # choose to make all details of their adoption public ... FUTON supports both (and mixed)
        # use cases", and its own clients and users may choose differently again. So this tab is
        # the layer where FUTON meets an organisation, stated in our terms, with Triangle Cubed's
        # words as the worked example.
        {"key": "tc", "tab": "Triangle Cubed (use case)",
         "where": "where FUTON meets an organisation",
         "draft": "Draft. Triangle Cubed plans to adopt FUTON; this shows what it would adopt.",
         "body": [
            ("h", "FUTON does the work. The organisation says what the work is for."),
            ("label", "What an adopter adds"),
            ("p", "FUTON's outer layer meets the organisation using it. The "
                  "organisation fills it in: who should gain, how value returns, and what counts "
                  "as outside proof. It decides what to publish and what to keep private, as can "
                  "each of its clients."),
            ("label", "Triangle Cubed's answers"),
            ("p", "{q:Build only what earns its place in the world we want to live in.}"),
            ("steps", [
                ("Who should gain.", "Value should {q:flow back to the builders, data "
                                     "contributors, and communities who make it possible}.", ts.get("B02")),
                ("How value returns.", "{q:Allocate and graduate}: credit the people, "
                                       "projects and data involved. FUTON: contributions "
                                       "attributed without extra work. Not built: valuing and "
                                       "paying them.", ts.get("B01")),
                ("Outside proof.", "They bring in outside customers. FUTON: logs in, "
                                        "demonstrated improvement out.", ts.get("B07"))]),
            ("label", "Three promises, in their words"),
            ("promises", [
                ("A way out.", "{q:A \"cube\" is an experiment with a way out.}", None),
                ("No marking its own work.", "{q:evidence, not enthusiasm}", None),
                ("Open model.", "{q:Realistic Evaluations} (our reading).", None)]),
            ("links", [("Their own page", "https://trianglecubed.co/about"),
                       ("Their loop", None), ("What stays private", None)])]},
    ]


# ---------------------------------------------------------------------------------------------
# Rendering.

QUOTE = re.compile(r"\{q:(.*?)\}", re.S)


def quotes_in(tab):
    out = []
    for item in tab["body"]:
        for part in _strings(item[1:]):
            out += QUOTE.findall(part)
    return out


def _strings(x):
    if isinstance(x, str):
        yield x
    elif isinstance(x, (list, tuple)):
        for y in x:
            yield from _strings(y)


def _inline(text, plain):
    """Sentence text with its {q:...} quotes set in quotation marks."""
    if plain:
        return QUOTE.sub(lambda m: "\u201c%s\u201d" % m.group(1), text)
    return "".join(("<q>%s</q>" if quoted else "%s") % html.escape(seg, quote=False)
                   for quoted, seg in _split_quotes(text))


def _split_quotes(text):
    pos = 0
    for m in QUOTE.finditer(text):
        if m.start() > pos:
            yield (False, text[pos:m.start()])
        yield (True, m.group(1))
        pos = m.end()
    if pos < len(text):
        yield (False, text[pos:])


def _state(state, plain):
    if state is None:
        return ""
    if not isinstance(state, State):
        raise TypeError("a state must be read from data (a State), not typed: %r" % (state,))
    if plain:
        return " [%s]" % state.label
    cls = "state" if state.source else "state unmeasured"
    return ' <span class="%s" title="%s">%s</span>' % (
        cls, html.escape((state.count + "; " if state.count else "") + "read from " + os.path.basename(state.source)
                         if state.source else "no source read"), html.escape(state.label))


def _link(text, target, plain, detail_ids):
    if target and target.startswith("@"):      # an anchor on this same page (cascade_live_page.py)
        target = "#" + target[1:]
    elif target and target.startswith("#"):
        if target[1:] not in detail_ids:
            target = None
        else:
            target = DETAIL_HREF + target
    if plain:
        return text + ("" if target else " (coming)")
    if not target:
        return '<span class="coming">%s (coming)</span>' % html.escape(text)
    return '<a href="%s">%s ▸</a>' % (html.escape(target), html.escape(text))


def render_tab(tab, plain=False, detail_ids=()):
    """One tab's top screen, as HTML, or as the plain text a reader sees (plain=True)."""
    out = []
    esc = (lambda s: s) if plain else (lambda s: html.escape(s, quote=False))
    if not plain:
        out.append('<p class="where">%s</p>' % esc(tab["where"]))
    else:
        out.append("%s — %s" % (tab["tab"], tab["where"]))
    if tab.get("draft"):
        out.append(tab["draft"] if plain else '<p class="draft">%s</p>' % esc(tab["draft"]))
    for item in tab["body"]:
        kind = item[0]
        if kind == "h":
            t = _inline(item[1], plain)
            out.append(t if plain else "<h1>%s</h1>" % t)
        elif kind == "label":
            out.append(item[1].upper() if plain else '<p class="label">%s</p>' % esc(item[1]))
        elif kind in ("p", "note"):
            t = _inline(item[1], plain)
            out.append(t if plain else '<p class="%s">%s</p>' % (kind, t))
        elif kind == "statenote":
            out.append(item[1] + _state(item[2], plain) if plain
                       else '<p class="note">%s%s</p>' % (esc(item[1]), _state(item[2], plain)))
        elif kind == "steps":
            rows = ["%s %s%s" % (v if plain else "<b>%s</b>" % esc(v), _inline(s, plain), _state(st, plain))
                    for v, s, st in item[1]]
            out.append("\n".join("%d. %s" % (i + 1, r) for i, r in enumerate(rows)) if plain
                       else "<ol>%s</ol>" % "".join("<li>%s</li>" % r for r in rows))
        elif kind == "promises":
            rows = ["%s %s%s" % (v if plain else "<b>%s</b>" % esc(v), _inline(s, plain), _state(st, plain))
                    for v, s, st in item[1]]
            out.append("\n".join(rows) if plain
                       else '<div class="promises">%s</div>' % "".join("<p>%s</p>" % r for r in rows))
        elif kind == "links":
            links = [_link(t, target, plain, detail_ids) for t, target in item[1]]
            out.append(" · ".join(links) if plain else '<p class="links">%s</p>' % " ".join(links))
        else:
            raise ValueError("unknown item kind %r" % kind)
    return "\n".join(out)


CSS = """
:root { --fg:#1c1c1c; --dim:#666; --line:#ddd; --accent:#8a4b00; --bg:#fdfcf9; }
body { margin:0; background:var(--bg); color:var(--fg); font:17px/1.5 Georgia, 'Times New Roman', serif; }
main { max-width:46rem; margin:0 auto; padding:1.2rem 1.2rem 3rem; }
header { font:14px/1.4 system-ui, sans-serif; color:var(--dim); margin-bottom:.4rem; }
input[name=tab] { position:absolute; opacity:0; }
nav { display:flex; gap:.3rem; border-bottom:1px solid var(--line); font:15px/1.3 system-ui, sans-serif; }
nav label { padding:.45rem .8rem; cursor:pointer; color:var(--dim); border:1px solid transparent; border-bottom:none; border-radius:5px 5px 0 0; }
section { display:none; }
#t-wm:checked ~ nav label[for=t-wm], #t-futon:checked ~ nav label[for=t-futon], #t-tc:checked ~ nav label[for=t-tc]
  { color:var(--fg); border-color:var(--line); background:#fff; font-weight:600; }
#t-wm:focus-visible ~ nav label[for=t-wm], #t-futon:focus-visible ~ nav label[for=t-futon], #t-tc:focus-visible ~ nav label[for=t-tc]
  { outline:2px solid var(--accent); }
#t-wm:checked ~ #p-wm, #t-futon:checked ~ #p-futon, #t-tc:checked ~ #p-tc { display:block; }
h1 { font-size:1.55rem; line-height:1.25; margin:.5rem 0 .7rem; }
.where { font:13px/1.3 system-ui, sans-serif; color:var(--dim); margin:.9rem 0 0; }
.draft { font:14px/1.4 system-ui, sans-serif; background:#fff4d6; border:1px solid #e3c770; padding:.4rem .6rem; border-radius:4px; }
.label { font:12px/1.3 system-ui, sans-serif; letter-spacing:.08em; text-transform:uppercase; color:var(--accent); margin:1rem 0 .15rem; }
p { margin:.25rem 0 .5rem; } ol { margin:.2rem 0 .5rem; padding-left:1.4rem; } li { margin:.12rem 0; }
.promises p { margin:.12rem 0; }
.state { font:12px/1.2 system-ui, sans-serif; color:var(--dim); border:1px solid var(--line); border-radius:9px; padding:0 .45rem; white-space:nowrap; }
.unmeasured { font-style:italic; }
.note { color:var(--dim); font-size:.95rem; }
.links { font:14px/1.6 system-ui, sans-serif; margin-top:.9rem; } .links a, .links span { margin-right:1rem; white-space:nowrap; }
.links a { color:var(--accent); } .coming { color:var(--dim); }
q { quotes:'\\201c' '\\201d'; }
footer { font:12px/1.4 system-ui, sans-serif; color:var(--dim); margin-top:2rem; border-top:1px solid var(--line); padding-top:.5rem; }
"""


def detail_ids():
    try:
        return set(re.findall(r'\bid="([^"]+)"', open(DETAIL, encoding="utf-8").read()))
    except OSError:
        return set()


def render_page(tab_list):
    ids = detail_ids()
    radios = "".join('<input type="radio" name="tab" id="t-%s"%s>' % (t["key"], " checked" if t["key"] == "futon" else "")
                     for t in tab_list)
    nav = "<nav>%s</nav>" % "".join('<label for="t-%s">%s</label>' % (t["key"], html.escape(t["tab"])) for t in tab_list)
    panels = "".join('<section id="p-%s">%s</section>' % (t["key"], render_tab(t, detail_ids=ids)) for t in tab_list)
    stamp = time.strftime("%Y-%m-%d %H:%M UTC", time.gmtime())
    return ("<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\">"
            "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
            "<title>FUTON: a guide</title><style>%s</style></head><body><main>"
            "<header>FUTON · a guide</header>%s%s%s"
            "<footer>Generated %s by futon3c/scripts/futon_guide.py. State labels are read from "
            "the project's own data at that time. Quoted Triangle Cubed sentences are from "
            "trianglecubed.co.</footer></main></body></html>\n" % (CSS, radios, nav, panels, stamp))


# ---------------------------------------------------------------------------------------------
# Checks.  Each returns a list of failures (empty when it passes).

def check_ids(tab):
    text = render_tab(tab, plain=True)
    return ["%s: id on the top screen: %s" % (tab["key"], m) for m in sorted(set(ID_PATTERN.findall(text)))]


def count_words(text):
    """Words are runs that start with a letter; list numerals and figures are not counted."""
    return len(re.findall(r"[A-Za-z][A-Za-z0-9'-]*", text.replace("\u2019", "'")))


def check_words(tab):
    n = count_words(render_tab(tab, plain=True))
    return ["%s: %d words on the top screen (limit %d)" % (tab["key"], n, MAX_WORDS)] if n > MAX_WORDS else []


def check_quotes(tab, source):
    return ["%s: not on Triangle Cubed's pages verbatim: %r" % (tab["key"], q)
            for q in quotes_in(tab) if normalise(q) not in source]


def check_states(tab):
    out = []
    for item in tab["body"]:
        states = [row[2] for row in item[1]] if item[0] in ("steps", "promises") else \
                 [item[2]] if item[0] == "statenote" else []
        for s in states:
            if s is None:
                continue
            if not isinstance(s, State):
                out.append("%s: a typed state, not read from data: %r" % (tab["key"], s))
            elif not s.source and s.label != NOT_MEASURED:
                out.append("%s: state %r has no source" % (tab["key"], s.label))
    return out


def run_checks(tab_list, source):
    fails = []
    for t in tab_list:
        fails += check_ids(t) + check_words(t) + check_states(t) + check_quotes(t, source)
    return fails


def bad_cases(tab_list, source):
    """One constructed bad page per check; each must be refused. Returns (refused, got through)."""
    import copy
    missed = []

    def futon():
        return copy.deepcopy(next(t for t in tab_list if t["key"] == "futon"))

    t = futon(); t["body"].append(("p", "The verdict lives at R9 and WR-0."))
    caught = []

    def expect(found, what):
        (caught if found else missed).append(what + (": " + found[0] if found else " was not caught"))

    expect(check_ids(t), "an id (R9, WR-0) on a top screen")
    t = futon(); t["body"].append(("p", "word " * MAX_WORDS))
    expect(check_words(t), "a top screen over %d words" % MAX_WORDS)
    t = futon(); t["body"].append(("p", "{q:Build only what earns its place in the world we hope to live in.}"))
    expect(check_quotes(t, source), "an altered Triangle Cubed quotation")
    t = futon(); t["body"].append(("promises", [("Typed.", "A label somebody typed.", "Running")]))
    expect(check_states(t), "a typed state label")
    t = futon(); t["body"].append(("promises", [("Sourceless.", "A label with no source.", State("Running", None))]))
    expect(check_states(t), "a state with no source")
    return caught, missed


def main(argv):
    tab_list = tabs()
    if len(argv) == 3 and argv[1] == "--text":
        print(render_tab(next(t for t in tab_list if t["key"] == argv[2]), plain=True, detail_ids=detail_ids()))
        return 0
    source = tc_text()
    fails = run_checks(tab_list, source)
    caught, missed = bad_cases(tab_list, source)
    for line in fails:
        print("FAIL " + line)
    for line in missed:
        print("BAD CASE NOT CAUGHT " + line)
    for t in tab_list:
        n = count_words(render_tab(t, plain=True))
        print("%-6s %3d words, %d quotes checked" % (t["key"], n, len(quotes_in(t))))
    if fails or missed:
        print("not published")
        return 1
    for line in caught:
        print("bad case refused: " + line[:150])
    print("checks pass; %d bad cases refused" % len(caught))
    if len(argv) == 2 and argv[1] == "--check":
        return 0
    tmp = OUT + ".tmp"
    with open(tmp, "w", encoding="utf-8") as f:
        f.write(render_page(tab_list))
    os.replace(tmp, OUT)
    print("wrote " + OUT)
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
