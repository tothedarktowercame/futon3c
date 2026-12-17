"""Build a read-only browse layer; never write to the canonical proof tree."""
from concurrent.futures import ThreadPoolExecutor
from datetime import datetime
from html import escape
from html.parser import HTMLParser
import json
from pathlib import Path
import re
import subprocess
import tempfile

from paperprinter_author_inventory import Blobs, ROOT, sha
from paperprinter_scheduler import records_path

# Only inert structure, text and MathML. Re-serialize escaped data instead of
# exposing a worktree's original HTML, CSS, URLs, or executable content.
TAGS = frozenset('''main section article header footer aside nav h1 h2 h3 h4 h5 h6 p div span
 strong b em i small u s sub sup mark q blockquote pre code kbd samp br hr ol ul li dl dt dd
 table thead tbody tfoot tr td th col colgroup caption details summary a
 math mrow mi mn mo mtext mspace ms mfrac msqrt mroot mstyle merror mpadded mphantom mfenced
 menclose msub msup msubsup munder mover munderover mmultiscripts mprescripts none
 mtable mtr mtd maligngroup malignmark semantics'''.split())
VOID = frozenset('br hr col'.split())
DROP = frozenset('head script style template svg iframe object annotation annotation-xml'.split())
ATTRS = frozenset('''class id title lang dir colspan rowspan scope headers start open display mathvariant
 mathsize mathcolor mathbackground scriptlevel displaystyle stretchy fence separator form
 lspace rspace largeop movablelimits accent accentunder symmetric linethickness notation
 columnalign rowalign columnspacing rowspacing width height depth voffset minsize maxsize'''.split())
PAGE = re.compile(r'[a-z][A-Za-z0-9]{5}\Z')
HEX = re.compile(r'[0-9a-f]{40}\Z')
PRE = r'''\documentclass{article}
\usepackage{amsmath,amssymb}
\newcommand{\leanref}[2]{#1}
\newcommand{\grammargap}[2]{\textbf{[gap #1: #2]}}
\providecommand{\seqsplit}[1]{#1}
\begin{document}
'''
CSS = '''body{font:16px/1.5 system-ui;color:#192635;margin:0}main{max-width:1250px;margin:auto;padding:1rem}header{padding:1rem;background:#fff4d6;border-bottom:2px solid #b37b10}header p{margin:.5rem 0}h1,h2{line-height:1.2}table{border-collapse:collapse}table.al{width:100%;table-layout:fixed}table.al>tbody>tr>td,table.al>tbody>tr>th{vertical-align:top;overflow-wrap:anywhere;padding:.5rem;border:1px solid #ddd}th,tr.part td{background:#eef3f9}pre{white-space:pre-wrap;overflow-wrap:anywhere}details{margin:.75rem 0}summary{cursor:pointer}math[display=block]{overflow:auto;max-width:100%}.sch{border-left:4px solid #aaa;padding:.3rem .55rem;margin:.4rem 0}.sch.defect{border-color:#c32f29}.sch.fixed{border-color:#277b3b}.kind,.prod,.site{font-size:.82rem;color:#495970}.missing{color:#a12218}.proof{overflow:auto;margin:0 0 1.3rem}.scroll{overflow:auto}@media(max-width:780px){table.al{min-width:960px}}'''


class InertHTML(HTMLParser):
    def __init__(self):
        super().__init__(convert_charrefs=True)
        self.out = []
        self.drop = []
        self.stack = []

    def handle_starttag(self, tag, attrs):
        if self.drop:
            if tag in DROP:
                self.drop.append(tag)
            return
        if tag in DROP:
            self.drop.append(tag)
        elif tag in TAGS:
            safe = []
            for k, v in attrs:
                if k in ATTRS or (tag == 'a' and k == 'href' and v and re.fullmatch(r'#[A-Za-z0-9_.:\-]+', v)):
                    safe.append(f' {k}="{escape(v or "", quote=True)}"')
            self.out.append('<' + tag + ''.join(safe) + '>')
            if tag not in VOID:
                self.stack.append(tag)

    def handle_startendtag(self, tag, attrs):
        self.handle_starttag(tag, attrs)
        self.handle_endtag(tag)

    def handle_endtag(self, tag):
        if self.drop:
            if tag == self.drop[-1]:
                self.drop.pop()
            return
        if tag in self.stack:
            while self.stack:
                last = self.stack.pop()
                self.out.append('</' + last + '>')
                if last == tag:
                    break

    def handle_data(self, data):
        if not self.drop:
            self.out.append(escape(data))


def inert(data):
    parser = InertHTML()
    parser.feed(data)
    parser.close()
    return ''.join(parser.out + ['</' + tag + '>' for tag in reversed(parser.stack)])


def doc(page, label, note, body, lean_url):
    # Defense in depth: none of the recovered bytes can supply CSS or script.
    return (f'<!doctype html><html lang="en"><meta charset="utf-8"><meta name="viewport" content="width=device-width">'
            '<meta http-equiv="Content-Security-Policy" content="default-src \'none\'; style-src \'unsafe-inline\'; base-uri \'none\'; form-action \'none\'">'
            f'<title>{page} — {label}</title><style>{CSS}</style><body><header><a href="../#page-{page}">Back to the page index</a>'
            f'<h1>{page} — {label}</h1><p>{note}</p><p><a href="{escape(lean_url, quote=True)}">Open pinned Lean source</a></p>'
            f'</header><main><div class="scroll">{body}</div></main></body></html>')


def retained(blobs, page, packet, lean_url, later_note=False):
    rev, path = packet['commit'], packet['html_path']
    if not HEX.fullmatch(rev) or path not in {f'{ROOT}/{folder}/{page}.html' for folder in ('html', 'source')}:
        raise ValueError(f'{page}: invalid retained HTML pointer')
    raw = blobs.get(rev, path)
    if raw is None or sha(raw) != packet['html_sha256']:
        raise ValueError(f'{page}: retained HTML differs from inventory')
    body = inert(raw.decode('utf-8'))
    note = ('Recovered agent-written informal proof and any scholia present in this copy. Not independently cleared. '
            'This reading copy omits active content and original styling; an empty Scholia column does not establish '
            f'that no notes are needed. Source commit <code>{rev}</code>; original HTML SHA-256 <code>{sha(raw)}</code>.')
    if later_note:
        note += ' A later review or blocker note exists in the inventory; it has not been resolved by publishing this copy.'
    return doc(page, 'Authored draft · unreviewed', note, body, lean_url), {
        'kind': 'draft', 'commit': rev, 'source_sha256': sha(raw)}


def conversion(executable, tex):
    with tempfile.TemporaryDirectory(prefix='paperprinter-preview-') as temp:
        source, output = Path(temp) / 'preview.tex', Path(temp) / 'preview.html'
        source.write_text(PRE + tex + '\n\\end{document}\n', encoding='utf-8')
        for _ in range(2):
            try:
                result = subprocess.run([str(executable), '--whatsout', 'fragment', '--format', 'html5',
                                         '--nodefaultresources', '--dest', output.name, source.name],
                                        cwd=temp, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, timeout=20)
            except subprocess.TimeoutExpired:
                return None
            if result.returncode == 0 and output.is_file() and output.stat().st_size:
                return inert(output.read_text(encoding='utf-8'))
            if result.returncode >= 0:
                break
    return None


def machine(page, path, lean_url, executable, fragment=None):
    raw = path.read_bytes()
    records = [json.loads(line) for line in raw.splitlines() if line.strip()]
    chunks, usable = [], 0
    for i, row in enumerate(records, 1):
        tex = row.get('proof')
        if not isinstance(tex, str) or not tex.strip() or row.get('error') or row.get('proof_error') or row.get('walk_exhausted'):
            continue
        usable += 1
        chunks.append((i, str(row['declaration']), tex))
    # Numeric headings let us detect a converter silently dropping any record.
    packet = '\n'.join(f'\\subsection*{{Printer record {i}}}\n{tex}\n' for i, _, tex in chunks)
    converted = conversion(executable, packet) if packet else None
    if converted and not all(re.search(rf'>\s*Printer record {i}\s*<', converted) for i, _, _ in chunks):
        converted = None
    if not usable:
        raise ValueError(f'{page}: approved records contain no usable proof text')
    mode = 'mathml' if converted else 'tex'
    labels = ''.join(f'<li>Record {i}: <code>{escape(name)}</code></li>' for i, name, _ in chunks)
    body = '<details><summary>Declaration names by printer record</summary><ul>' + labels + '</ul></details>'
    if converted:
        body += '<section class="proof">' + converted + '</section>'
    else:
        body += '<p>Math conversion did not produce a complete page; showing the original printer TeX instead.</p>'
        body += ''.join(f'<h2>Record {i}: {escape(name)}</h2><pre>{escape(tex)}</pre>' for i, name, tex in chunks)
    unavailable = ('<p>Not rendered: ' + ', '.join(f'<code>{escape(str(row["declaration"]))}</code>'
                   for i, row in enumerate(records, 1) if i not in {n for n, _, _ in chunks}) + '.</p>') if usable < len(records) else ''
    note = ('Automatically generated PaperPrinter output from the recorded proof text. No full agent-written '
            'aligned explanation or scholia is supplied by this view. Compare with Lean before relying on it. '
            f'Usable proof records: {usable}/{len(records)}. Records run <code>{escape(path.parent.parent.name)}</code>.')
    partial = ''
    if fragment:
        ref, fragment_html = fragment
        partial = ('<details><summary>Read the separately retained partial author draft</summary>'
                   '<p>This fragment is unfinished; it is not merged into the machine output. Source commit '
                   f'<code>{ref["commit"]}</code>.</p>{fragment_html}</details>')
    return doc(page, 'Printer-only preview', note, partial + body + unavailable, lean_url), {
        'kind': 'printer', 'mode': mode, 'run': path.parent.parent.name, 'source_sha256': sha(raw),
        'usable': usable, 'records': len(records)} | ({'partial': fragment[0]} if fragment else {})


def partial_blob(repo, blobs, page, ref):
    if not ref or not HEX.fullmatch(ref['commit']):
        return None
    rev = ref['commit']
    paths = subprocess.check_output(['git', '-C', str(repo), 'diff-tree', '--no-commit-id',
                                     '--name-only', '--diff-filter=AM', '-r', rev, '--', ROOT], text=True).splitlines()
    variants = [path for path in paths if re.fullmatch(re.escape(page) + r'(?:[-_][^/]+)?\.html', Path(path).name)]
    if len(variants) != 1:
        return None
    data = blobs.get(rev, variants[0])
    return ({'commit': rev, 'path': variants[0], 'sha256': sha(data)}, inert(data.decode('utf-8'))) if data else None


def build(target, inventory, lean_url, repo, executable):
    target.mkdir()
    supplied = {}
    jobs = []

    def save(page, result):
        text, witness = result
        data = text.encode('utf-8')
        (target / (page + '.html')).write_bytes(data)
        supplied[page] = witness | {'html_sha256': sha(data)}

    with subprocess.Popen(['git', '-C', str(repo), 'cat-file', '--batch'], stdin=subprocess.PIPE,
                          stdout=subprocess.PIPE) as proc:
        blobs = Blobs(proc)
        try:
            for page, row in sorted(inventory['rows'].items()):
                if not PAGE.fullmatch(page):
                    raise ValueError(f'invalid page id {page!r}')
                candidate = row['evidence'].get('packet')
                if candidate:
                    blocker = row['evidence'].get('blocked')
                    later = blocker and datetime.fromisoformat(blocker['at']) > datetime.fromisoformat(candidate['at'])
                    save(page, retained(blobs, page, candidate, lean_url(page), later))
                elif row.get('approved_records_run'):
                    path = records_path(page)
                    if path is None or path.parent.parent.name != row['approved_records_run']:
                        raise ValueError(f'{page}: approved records differ from inventory; rebuild inventory first')
                    fragment = (partial_blob(repo, blobs, page, row['evidence'].get('partial'))
                                if row['category'] == 'partial' else None)
                    jobs.append((page, path, lean_url(page), executable, fragment))
        finally:
            proc.stdin.close()
        if proc.wait() != 0:
            raise ValueError('git cat-file failed')
    with ThreadPoolExecutor(max_workers=2) as pool:
        for job, result in zip(jobs, pool.map(lambda args: machine(*args), jobs)):
            save(job[0], result)
    return supplied


def verify(directory, rows, pages):
    if set(rows) - set(pages) or {file.name for file in directory.iterdir()} != {f'{page}.html' for page in rows}:
        raise ValueError('browse assets differ from unpublished page set or receipt')
    for page, witness in rows.items():
        file = directory / f'{page}.html'
        if file.is_symlink() or sha(file.read_bytes()) != witness['html_sha256']:
            raise ValueError(f'{page}: browse asset hash differs from receipt')
