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
HEX64 = re.compile(r'[0-9a-f]{64}\Z')
PRE = r'''\documentclass{article}
\usepackage{amsmath,amssymb}
\newcommand{\leanref}[2]{#1}
\newcommand{\grammargap}[2]{\textbf{[gap #1: #2]}}
\providecommand{\seqsplit}[1]{#1}
\begin{document}
'''
# Frozen presentation baseline from the published b97A01 proof. Only reading
# copies use these extensions; canonical proof HTML and its hash stay intact.
CSS = '''body{font:15px/1.45 Georgia,serif;margin:0;color:#1f2933}
header{padding:16px 24px;border-bottom:1px solid #d9e2ec}
header h1{font:600 20px system-ui;margin:0 0 6px}
header p{margin:2px 0;color:#52606d;font-size:13px}
table.al{border-collapse:collapse;width:100%;table-layout:fixed}
table.ltx_equationgroup,table.ltx_equation{margin:.3em 0}
.ltx_eqn_cell{padding:0 .3em;vertical-align:baseline}
table.al>tbody>tr>th{position:sticky;top:0;background:#f5f7fa;font:600 13px system-ui;text-align:left;padding:8px;border-bottom:1px solid #bcccdc;z-index:1}
table.al>tbody>tr>td{vertical-align:top;padding:8px 10px;border-bottom:1px solid #e4e7eb;overflow-wrap:anywhere}
table.al tr.part td{background:#eef2f7;font:600 14px system-ui;padding:6px 10px}
pre{margin:0;font:12px/1.4 ui-monospace,monospace;white-space:pre-wrap}
.ln{color:#9aa5b1;user-select:none}
.site{font:10px ui-monospace,monospace;color:#829ab1;margin:1px 0 4px 0}
.site span{border-bottom:1px dotted #bcccdc;cursor:help}
.prod{display:inline-block;font:600 11px system-ui;color:#334e68;background:#dceefb;border-radius:3px;padding:0 5px;margin-right:6px}
.step{margin:0 0 6px;overflow-x:auto;overflow-y:hidden;padding:2px 0}
.stmt{background:#f7f9fc;padding:4px 6px;border-radius:3px}
.silent{margin:0 0 6px;color:#7b8794;font:12px system-ui}
.step .ltx_p{display:inline}
.sch{margin:0 0 8px;padding-left:8px;border-left:3px solid #cbd2d9}
.sch.defect{border-color:#d64545}.sch.fixed{border-color:#2f9e44}.sch.blackbox{border-color:#2680c2}.sch.divergence{border-color:#8d6e00}.sch.encoding{border-color:#7b61ff}
.kind{font:600 11px system-ui;text-transform:uppercase;letter-spacing:.03em;color:#52606d}
.ltx_p{margin:0 0 4px}
math{font-size:1.05em}
mtable{row-gap:.25em}
mtable mtd{padding:.1em .2em}
.missing{color:#b00}
body>header>a,body>header code{overflow-wrap:anywhere}
body>header>a{font:500 13px system-ui}
body>header{background:#f5f7fa}
main>.scroll>header{background:white}
main>.scroll>header>h1:first-child{display:none}
main>.scroll>section:not(.proof),main>.scroll>details,main>.scroll>p{margin:12px 24px}
main>.scroll>section.proof{max-width:88ch;padding:0 24px}
main>.scroll>details>summary{cursor:pointer}
main .proof pre,main>.scroll>pre{overflow-wrap:anywhere}
table.al>colgroup>col:nth-child(1){width:24%}
table.al>colgroup>col:nth-child(2){width:26%}
table.al>colgroup>col:nth-child(3),table.al>colgroup>col:nth-child(4){width:25%}
@media(max-width:780px){main>.scroll{overflow-x:auto}table.al:has(>colgroup){min-width:900px}}
'''


class InertHTML(HTMLParser):
    def __init__(self, id_prefix=""):
        super().__init__(convert_charrefs=True)
        self.id_prefix = id_prefix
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
                    if v and k == 'id':
                        v = self.id_prefix + v
                    elif v and k == 'href':
                        v = '#' + self.id_prefix + v[1:]
                    elif v and k == 'headers' and self.id_prefix:
                        v = ' '.join(self.id_prefix + token for token in v.split())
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


def inert(data, id_prefix=""):
    parser = InertHTML(id_prefix)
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


def tex_group_end(text, start):
    """First position after a balanced TeX group, or None."""
    if start >= len(text) or text[start] != '{':
        return None
    depth, i = 1, start + 1
    while i < len(text):
        if text[i] == '\\':
            i += 2  # includes escaped braces
            continue
        if text[i] == '{':
            depth += 1
        elif text[i] == '}':
            depth -= 1
            if not depth:
                return i + 1
        i += 1
    return None


def exposed_script(label, marker):
    """A script at the surface of the label, not in a nested TeX argument."""
    depth, i = 0, 0
    while i < len(label):
        char = label[i]
        if char == '\\':
            if label[i + 1:i + 2] in ('{', '}'):
                depth = depth + 1 if label[i + 1] == '{' else max(0, depth - 1)
            i += 2
            continue
        if char == '{':
            i = tex_group_end(label, i) or len(label)
            continue
        if char in '([':
            depth += 1
        elif char in ')]':
            depth = max(0, depth - 1)
        elif char == marker and not depth:
            return True
        i += 1
    return False


# The renderer emits these compact atoms in repeated-script forms. Match
# complete bases and first scripts, not arbitrary commands or nested TeX.
SCRIPTED_ATOM = re.compile(
    r"(?<![\w\\])(?:\\operatorname\{[A-Za-z]+\}|\{[A-Za-z]\}|[A-Za-z])"
    r"'?(?P<mark>[\^_])\{[^{}\n]+\}"
    r"(?P<outer>[\^_'])")
OPERATOR_PROSE = re.compile(r'\\leanref\{the definition of (\\operatorname\{[A-Za-z]+(?:\\ [A-Za-z]+)*\})(?=\}\{)')
MISSING_SUMMAND = re.compile(r'\\sum_\{n \\geq 0\} (?=_n\(p,\\ldots,p\))')


def render_tex(tex):
    """Lower retained PaperPrinter markup to safe TeX, without changing its record."""
    edits = []
    for match in SCRIPTED_ATOM.finditer(tex):
        mark, outer = match['mark'], match['outer']
        if mark == outer or (mark == '^' and outer == "'"):
            edits.extend(((match.start(), r'\left('), (match.start('outer'), r'\right)')))
    for match in OPERATOR_PROSE.finditer(tex):
        edits.extend(((match.start(1), r'\('), (match.end(1), r'\)')))
    for match in MISSING_SUMMAND.finditer(tex):
        # No operand was printed. Preserve the hole rather than inventing p.
        edits.append((match.end(), r'\square'))
    for token in re.finditer(r'\\(grammargap|leanref)\{', tex):
        a = token.end() - 1
        b = tex_group_end(tex, a)
        if b is None:
            continue
        end = tex_group_end(tex, b)
        if end is None:
            continue
        if token[1] == 'grammargap':
            reason = tex[b + 1:end - 1]
            # Plain diagnostic prose, not an opportunity to rewrite TeX math.
            if re.fullmatch(r'[^{}\\$]*', reason):
                edits.extend((b + 1 + i, '\\') for i, ch in enumerate(reason) if ch == '_')
        else:
            label, outer = tex[a + 1:b - 1], tex[end:end + 1]
            if ((outer == '^' and '^' in label)
                    or (outer == '_' and exposed_script(label, '_'))
                    or (outer == "'" and exposed_script(label, '^'))):
                # A link is transparent in TeX. Make its already-scripted
                # label the complete base of the outer script.
                edits.extend(((token.start(), r'\left('), (end, r'\right)')))
    pieces, previous = [], 0
    for i, prefix in sorted(edits):
        pieces.extend((tex[previous:i], prefix))
        previous = i
    return ''.join(pieces) + tex[previous:]


def conversion(executable, tex, *, id_prefix="", diagnostics=None, normalize_saved_tex=True):
    with tempfile.TemporaryDirectory(prefix='paperprinter-preview-') as temp:
        source, output = Path(temp) / 'preview.tex', Path(temp) / 'preview.html'
        body = render_tex(tex) if normalize_saved_tex else tex
        source.write_text(PRE + body + '\n\\end{document}\n', encoding='utf-8')
        for _ in range(2):
            try:
                result = subprocess.run([str(executable), '--whatsout', 'fragment', '--format', 'html5',
                                         '--nodefaultresources', '--dest', output.name, source.name],
                                        cwd=temp, stdout=subprocess.DEVNULL,
                                         stderr=subprocess.PIPE if diagnostics is not None else subprocess.DEVNULL,
                                         timeout=20)
            except subprocess.TimeoutExpired:
                return None
            if result.returncode == 0 and output.is_file() and output.stat().st_size:
                if diagnostics is not None:
                    diagnostics.extend(re.findall(rb'^Error:([^ \r\n]+)', result.stderr, re.M))
                return inert(output.read_text(encoding='utf-8'), id_prefix)
            if result.returncode >= 0:
                break
    return None


LEAN_DECL = re.compile(r'^(?:(?:private|protected|noncomputable|local|scoped)\s+)*'
                       r'(?:theorem|lemma|def|abbrev|instance|structure|inductive|class)\s+([^\s(:]+)')


def lean_index_ranges(ilean, module, line_count, names):
    """Read exact declaration spans from a Lean index built from the displayed source.

    The caller must bind the index to that source; an .ilean does not contain
    a hash of Main.lean. Coordinates are zero-based LSP lines/columns.
    """
    index = json.loads(ilean)
    if (not isinstance(index, dict) or index.get('version') != 5 or index.get('module') != module
            or not isinstance(index.get('decls'), dict)):
        raise ValueError(f'{module}: unexpected Lean declaration index')
    ranges = {}
    for name in names:
        span = index['decls'].get(name)
        if (not isinstance(span, list) or len(span) != 8
                or any(type(coord) is not int or coord < 0 for coord in span)
                or span[:2] >= span[2:4]):
            raise ValueError(f'{name}: missing or invalid exact Lean declaration span')
        lo, hi = span[0], span[2] + (span[3] > 0)
        if not 0 <= lo < hi <= line_count:
            raise ValueError(f'{name}: Lean declaration span is outside the displayed source')
        ranges[name] = (lo, hi)
    spans = sorted(ranges.values())
    if any(right[0] < left[1] for left, right in zip(spans, spans[1:])):
        raise ValueError(f'{module}: Lean declaration line ranges overlap')
    return ranges


def declaration_preview(chunks, converted, lean, lean_url, *, ranges=None, archived=False, missing=(), source_notes=()):
    """Pair whole saved declarations, not individual printer sentences."""
    lines = lean.decode('utf-8').splitlines()
    by_name = {}
    for offset, line in enumerate(lines if ranges is None else ()):
        match = LEAN_DECL.match(line)
        if not match:
            continue
        stop = offset + 1
        while stop < len(lines) and (not lines[stop].strip() or lines[stop][0].isspace()):
            stop += 1
        while stop > offset + 1 and not lines[stop - 1].strip():
            stop -= 1
        by_name.setdefault(match[1], []).append((offset, stop))

    outer = re.fullmatch(r'\s*<article class="ltx_document">\s*(.*?)\s*</article>\s*', converted, re.S)
    if not outer:
        raise ValueError('unsupported converter document wrapper for declaration table')
    opener = re.compile(r'<section\b[^>]*\bclass="ltx_subsection"[^>]*>\s*'
                        r'<h2\b[^>]*>Printer record (\d+)</h2>')
    source = outer[1]
    heads = list(opener.finditer(source))
    if ([int(head[1]) for head in heads] != [i for i, _, _ in chunks]
            or not heads or source[:heads[0].start()].strip()):
        raise ValueError('declaration table requires exactly the original printer headings')
    matched = []
    used_ranges = set()

    def pair(record, name, content):
        candidates = ([ranges[name]] if name in ranges else []) if ranges is not None else by_name.get(
            name, by_name.get(name.rsplit('.', 1)[-1], []))
        if len(candidates) != 1 or candidates[0] in used_ranges:
            raise ValueError(f'{name}: cannot join a unique Lean declaration to printer record {record}')
        lo, hi = candidates[0]
        used_ranges.add((lo, hi))
        matched.append((lo, hi, record, name, content))

    for k, ((record, name, _), head) in enumerate(zip(chunks, heads)):
        end = heads[k + 1].start() if k + 1 < len(heads) else len(source)
        inner = source[head.end():end].strip()
        if not inner.endswith('</section>') or not inner[:-len('</section>')].strip():
            raise ValueError(f'{name}: malformed or empty printer section')
        pair(record, name, inner[:-len('</section>')])
    for record, name in missing:
        pair(record, name, None)

    notes_by_record = {}
    unjoined = []
    for first, last, prose in source_notes:
        if (archived or type(first) is not int or type(last) is not int
                or not 1 <= first <= last <= len(lines) or not isinstance(prose, str) or not prose.strip()):
            raise ValueError('invalid retained explanation source range')
        note = (f'<div class="step"><a href="{escape(lean_url, quote=True)}#L{first}-L{last}">'
                f'Lean {first}–{last}</a><p>{escape(prose)}</p></div>')
        owners = [record for lo, hi, record, _, _ in matched if lo < first <= last <= hi]
        if len(owners) == 1:
            notes_by_record.setdefault(owners[0], []).append(note)
        else:
            unjoined.append((first - 1, last, note))

    def listing(lo, hi):
        return '\n'.join(f'<span class="ln">{i + 1}</span> {escape(lines[i])}' for i in range(lo, hi))

    rows = []
    silent = '<p class="silent">Not yet authored</p>'
    for lo, hi, record, name, content in sorted(matched):
        location = (f'Archived Lean {lo + 1}–{hi}' if archived else
                    f'<a href="{escape(lean_url, quote=True)}#L{lo + 1}-L{hi}">Lean {lo + 1}–{hi}</a>')
        printer = (f'<div class="step"><span class="prod">Saved printer record {record}</span>{content}</div>'
                   if content is not None else '<p class="missing">No usable saved printer proof</p>')
        prose = ''.join(notes_by_record.get(record, ())) or silent
        rows.append((lo, f'<tr class="part" id="record-{record}"><td colspan="4">{escape(name)}</td></tr>'
                     f'<tr class="declaration"><td>{location}<pre>{listing(lo, hi)}</pre></td><td>{printer}</td>'
                     f'<td>{prose}</td><td>{silent}</td></tr>'))
    for lo, hi, note in unjoined:
        rows.append((lo, f'<tr class="part"><td colspan="4">Retained explanation · Lean {lo + 1}–{hi}</td></tr>'
                     f'<tr class="declaration"><td><pre>{listing(lo, hi)}</pre></td>'
                     '<td><p class="missing">No exact declaration pairing for this source range</p></td>'
                     f'<td>{note}</td><td>{silent}</td></tr>'))
    return ('<table class="al"><colgroup><col><col><col><col></colgroup><tbody>'
            '<tr><th scope="col">Lean</th><th scope="col">PaperPrinter</th>'
            '<th scope="col">Informal, following Lean</th><th scope="col">Scholia</th></tr>'
            + ''.join(row for _, row in sorted(rows, key=lambda item: item[0])) + '</tbody></table>')


def machine(page, path, lean_url, executable, fragment=None, recovery=None, aligned=None, table_lean=None,
            *, table_ilean=None, archived_lean_revision=None, allow_missing_table_proofs=False,
            fresh_records=False, source_notes=None, record_origin=None):
    """Make a reading copy. For a new producer run, verify its raw TeX, not archive repairs.

    The caller binds the records to the producer and Lean inputs. Fresh mode
    rejects incomplete batches and converter errors; it does not attest authorship.
    """
    if fresh_records and (recovery is not None or archived_lean_revision is not None or allow_missing_table_proofs):
        raise ValueError(f'{page}: fresh records cannot use archive recovery or missing proof rows')
    raw = path.read_bytes()
    records = [json.loads(line) for line in raw.splitlines() if line.strip()]
    chunks, usable = [], 0
    for i, row in enumerate(records, 1):
        tex = row.get('proof')
        if not isinstance(tex, str) or not tex.strip() or row.get('error') or row.get('proof_error') or row.get('walk_exhausted'):
            continue
        usable += 1
        chunks.append((i, str(row['declaration']), tex))
    exact_ranges = None
    usable_ordinals = {i for i, _, _ in chunks}
    missing = []
    if allow_missing_table_proofs and table_ilean is None:
        raise ValueError(f'{page}: missing proof rows require an exact Lean index')
    if archived_lean_revision is not None and (table_ilean is None or not HEX.fullmatch(archived_lean_revision)):
        raise ValueError(f'{page}: archived table requires an exact Lean index and full source revision')
    if table_ilean is not None:
        module = f'problems.{page}.lean.Main'
        if (table_lean is None or {r.get('module') for r in records} != {module}
                or not usable or (usable != len(records) and not allow_missing_table_proofs)):
            raise ValueError(f'{page}: indexed declaration table requires all usable Main records and Lean source')
        names = [r['declaration'] for r in records]
        if any(not isinstance(name, str) or not name for name in names) or len(set(names)) != len(records):
            raise ValueError(f'{page}: indexed declaration table requires unique record names')
        exact_ranges = lean_index_ranges(table_ilean, module, len(table_lean.decode().splitlines()), names)
        missing = [(i, name) for i, name in enumerate(names, 1) if i not in usable_ordinals]
    notes = ()
    if source_notes is not None:
        if exact_ranges is None or archived_lean_revision or aligned:
            raise ValueError(f'{page}: retained source notes need a current exact index')
        saved = json.loads(source_notes)
        if (not isinstance(saved, dict) or saved.get('lean_sha256') != sha(table_lean)
                or not isinstance(saved.get('rows'), list) or not saved['rows']):
            raise ValueError(f'{page}: retained source notes do not bind to displayed Lean')
        notes = saved['rows']
    # Keep the exact, ordered declaration headings across all fragments.
    # The explicit recovery batch limit avoids aggregating otherwise nonfatal
    # TeX diagnostics into LaTeXML's fatal per-document error threshold.
    batch_limit = (recovery or {}).get('preview_batch_records')
    batches = []
    diagnostics = []
    def packet(batch):
        return '\n'.join(f'\\subsection*{{Printer record {i}}}\n{tex}\n' for i, _, tex in batch)

    if fresh_records:
        if not usable or usable != len(records):
            raise ValueError(f'{page}: fresh records require every proof to be usable')
        converted = conversion(executable, packet(chunks), id_prefix=f'pp-{page}-0-',
                               diagnostics=diagnostics, normalize_saved_tex=False)
        if not converted or re.findall(r'>\s*Printer record (\d+)\s*<', converted) != [str(i) for i, _, _ in chunks]:
            raise ValueError(f'{page}: fresh records require all HTML headings in record order')
        if diagnostics:
            raise ValueError(f'{page}: fresh raw TeX requires zero converter errors (got {len(diagnostics)})')
    elif batch_limit is not None:
        if type(batch_limit) is not int or batch_limit < 1:
            raise ValueError(f'{page}: invalid preview batch limit')
        parts = []
        for offset in range(0, len(chunks), batch_limit):
            batch = chunks[offset:offset + batch_limit]
            part = conversion(executable, packet(batch), id_prefix=f'pp-{page}-{offset}-', diagnostics=diagnostics)
            if not part or re.findall(r'>\s*Printer record (\d+)\s*<', part) != [str(i) for i, _, _ in batch]:
                raise ValueError(f'{page}: incomplete HTML math conversion for records {batch[0][0]}–{batch[-1][0]}')
            parts.append(part)
            batches.append(len(batch))
        converted = ''.join(parts)
    else:
        if exact_ranges is not None:
            converted = conversion(executable, packet(chunks), id_prefix=f'pp-{page}-0-', diagnostics=diagnostics)
        else:
            converted = conversion(executable, packet(chunks)) if chunks else None
        if converted and not all(re.search(rf'>\s*Printer record {i}\s*<', converted) for i, _, _ in chunks):
            converted = None
    if not usable:
        raise ValueError(f'{page}: approved records contain no usable proof text')
    mode = 'mathml' if converted else 'tex'
    labels = ''.join(f'<li>Record {i}: <code>{escape(name)}</code></li>' for i, name, _ in chunks)
    body = '<details><summary>Declaration names by printer record</summary><ul>' + labels + '</ul></details>'
    if table_lean is not None:
        if not converted:
            raise ValueError(f'{page}: declaration table requires rendered printer output')
        if exact_ranges is not None and diagnostics:
            raise ValueError(f'{page}: indexed declaration table requires zero converter errors (got {len(diagnostics)})')
        body = declaration_preview(chunks, converted, table_lean, lean_url, ranges=exact_ranges,
                                   archived=archived_lean_revision is not None, missing=missing, source_notes=notes)
    elif converted:
        body += '<section class="proof">' + converted + '</section>'
    else:
        body += '<p>Math conversion did not produce a complete page; showing the original printer TeX instead.</p>'
        body += ''.join(f'<h2>Record {i}: {escape(name)}</h2><pre>{escape(tex)}</pre>' for i, name, tex in chunks)
    if batches or exact_ranges is not None:
        original = ''.join(f'<h3>Record {i}: {escape(name)}</h3><pre>{escape(tex)}</pre>' for i, name, tex in chunks)
        body += '<details><summary>Original printer TeX</summary>' + original + '</details>'
    unavailable = ('<p>Not rendered: ' + ', '.join(f'<code>{escape(str(row["declaration"]))}</code>'
                   for i, row in enumerate(records, 1) if i not in usable_ordinals) + '.</p>') if usable < len(records) and not missing else ''
    note = ('Automatically generated PaperPrinter output from the recorded proof text. No full agent-written '
            'aligned explanation or scholia is supplied by this view. Compare with Lean before relying on it. '
            f'Usable proof records: {usable}/{len(records)}. Records run <code>{escape(path.parent.parent.name)}</code>.')
    partial = ''
    if fragment:
        ref, fragment_html = fragment
        partial = ('<details><summary>Read the separately retained partial author draft</summary>'
                   '<p>This fragment is unfinished; it is not merged into the machine output. Source commit '
                   f'<code>{ref["commit"]}</code>.</p>{fragment_html}</details>')
    label = 'Printer-only preview'
    kind = 'printer'
    if recovery:
        note = (f'{escape(recovery["note"])} Usable saved records: {usable}/{len(records)}. '
                'Recovered for reading; this is not acceptance evidence.')
    if record_origin:
        note += ' ' + escape(record_origin)
    if table_lean is not None:
        if missing:
            note += (f' {len(missing)} declarations have no usable saved printer proof; those cells are marked below. '
                     'Informal proof and scholia are not yet authored.')
        elif notes:
            note += ' Retained explanations follow their witnessed Lean ranges; this is not step alignment or review. Scholia are not yet authored.'
        else:
            note += ' Rows pair each Lean declaration with its saved printer output. Informal proof and scholia are not yet authored.'
    if archived_lean_revision is not None:
        note += (f' The Lean column shows the source used for these records (<code>{archived_lean_revision}</code>), '
                 'not the newer Lean behind the page header link.')
    if not fresh_records and converted and any(MISSING_SUMMAND.search(tex) for _, _, tex in chunks):
        note += ' A square marks a summand whose base is missing from the saved printer text.'
    if diagnostics:
        note += (f' The converter reported {len(diagnostics)} recoverable TeX errors. '
                 'Compare suspect formulas with the original printer TeX or Lean.')
    if notes:
        label, kind = 'Authored draft · unreviewed', 'draft'
    if aligned:
        label, kind = 'Authored draft · unreviewed', 'draft'
        note += ' The explanation is aligned by Lean source range, not checked for per-site coverage or full scholia.'
        body = aligned + '<details><summary>Recovered PaperPrinter record output</summary>' + body + '</details>'
    witness = {'kind': kind, 'mode': mode, 'run': path.parent.parent.name, 'source_sha256': sha(raw),
               'usable': usable, 'records': len(records)}
    if batches or exact_ranges is not None or fresh_records:
        witness.update(conversion_batches=batches or [usable], conversion_errors=len(diagnostics))
    if fresh_records:
        witness['tex_input'] = 'raw-producer'
    if exact_ranges is not None:
        witness['declaration_table'] = {'rows': len(records), 'lean_sha256': sha(table_lean), 'ilean_sha256': sha(table_ilean)}
        if notes:
            witness['declaration_table']['source_notes_sha256'] = sha(source_notes)
            witness['declaration_table']['source_notes'] = len(notes)
        if missing:
            witness['declaration_table']['missing_proof_rows'] = len(missing)
        if archived_lean_revision is not None:
            witness['declaration_table']['archived_lean_revision'] = archived_lean_revision
    if fragment:
        witness['partial'] = fragment[0]
    if recovery:
        witness['recovered'] = recovery
    contents = body + unavailable + partial if exact_ranges is not None else partial + body + unavailable
    return doc(page, label, note, contents, lean_url), witness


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


def materialize_recovered(target, existing, inventory, storage, lean_repo, lean_rev, lean_url, executable):
    """Use only the explicitly witnessed render records; never admit them to scheduler inputs."""
    config = Path(__file__).resolve().parents[1] / 'config'
    pins = json.loads((config / 'paperprinter-recovered-renders.json').read_bytes())
    for page, pin in pins.items():
        row = inventory['rows'].get(page)
        if row is None or row.get('approved_records_run') or row['evidence'].get('packet'):
            continue  # a canonical input or a newer retained draft takes precedence
        prior = existing.get(page)
        if prior:
            old_pin = prior.get('recovered')
            if not old_pin or all(old_pin.get(k) == v for k, v in pin.items()):
                continue
        path = storage / pin['records']
        raw = path.read_bytes()
        decls = (storage / f'paperprinter-corpus/decls/{page}.decls.tsv').read_bytes()
        expected = {tuple(line.split('\t')[:2]) for line in decls.decode().splitlines() if line}
        records = [json.loads(line) for line in raw.splitlines() if line.strip()]
        declared = {(r['module'], r['declaration']) for r in records}
        if (sha(raw) != pin['records_sha256'] or sha(decls) != pin['declarations_sha256']
                or declared != expected or len(records) != len(expected)
                or any(not r.get('proof') or any(r.get(k) for k in ('error', 'proof_error', 'walk_exhausted')) for r in records)):
            raise ValueError(f'{page}: recovery evidence does not cover the exact pinned declarations')
        draft = config / f'paperprinter-{page}-aligned-draft.json'
        aligned = None
        if draft.is_file():
            lean = subprocess.check_output(['git', '-C', str(lean_repo), 'show', f'{lean_rev}:problems/{page}/lean/Main.lean'])
            # Bind authored ranges to one exact Lean source, not whatever HEAD contains.
            content = json.loads(draft.read_bytes())
            if sha(lean) != content['lean_sha256']:
                raise ValueError(f'{page}: aligned draft Lean source changed')
            lines = lean.decode().splitlines()
            cells = []
            for lo, hi, prose in content['rows']:
                if not 1 <= lo <= hi <= len(lines):
                    raise ValueError(f'{page}: invalid aligned source range')
                cells.append(f'<tr><td><a href="{escape(lean_url(page), quote=True)}#L{lo}-L{hi}">Lean {lo}–{hi}</a>'
                             f'<pre>{escape(chr(10).join(lines[lo-1:hi]))}</pre></td><td>{escape(prose)}</td></tr>')
            aligned = ('<h2>Informal proof following Lean</h2><table class="al"><tbody>'
                       '<tr><th>Lean source</th><th>Explanation</th></tr>' + ''.join(cells) + '</tbody></table>')
            pin = pin | {'alignment_sha256': sha(draft.read_bytes()), 'lean_sha256': sha(lean)}
        table_lean = None
        if pin.get('declaration_table_lean_sha256'):
            table_lean = subprocess.check_output(['git', '-C', str(lean_repo), 'show',
                                                  f'{lean_rev}:problems/{page}/lean/Main.lean'])
            if sha(table_lean) != pin['declaration_table_lean_sha256']:
                raise ValueError(f'{page}: declaration table Lean source changed')
        text, witness = machine(page, path, lean_url(page), executable, recovery=pin, aligned=aligned,
                                table_lean=table_lean)
        if witness['source_sha256'] != pin['records_sha256']:
            raise ValueError(f'{page}: render records changed while building the preview')
        if pin.get('require_clean_preview') and (witness['mode'] != 'mathml' or witness.get('conversion_errors') != 0):
            raise ValueError(f'{page}: expected complete MathML without converter errors')
        data = text.encode('utf-8')
        (target / f'{page}.html').write_bytes(data)
        existing[page] = witness | {'html_sha256': sha(data)}


def restyle(directory, rows):
    """Replace only our generated style block on witnessed inert copies."""
    style = ('<style>' + CSS + '</style>').encode('utf-8')
    for page, witness in rows.items():
        file = directory / f'{page}.html'
        before = file.read_bytes()
        if sha(before) != witness['html_sha256']:
            raise ValueError(f'{page}: reading copy changed before restyling')
        start = before.find(b'<style>')
        stop = before.find(b'</style>', start)
        header = before.find(b'<body><header>')
        if not 0 <= start < stop < header or before.count(b'<style>') != 1:
            raise ValueError(f'{page}: unexpected reading-copy style wrapper')
        after = before[:start] + style + before[stop + len(b'</style>'):]
        if after != before:
            file.write_bytes(after)
            witness['html_sha256'] = sha(after)


def has_standard_columns(data):
    """Recognize the header row of the first proof table, not nested math tables."""
    start = re.search(rb'<table\b[^>]*>', data)
    header = re.search(rb'<tr\b[^>]*>(.*?)</tr>', data[start.end():], re.S) if start else None
    names = re.findall(rb'<th\b[^>]*>\s*([^<]+?)\s*</th>', header[1]) if header else []
    return (len(names) == 4 and names[0] == b'Lean' and
            names[1] in (b'PaperPrinter', b'PaperPrinter (grammar production)') and
            names[2:] == [b'Informal, following Lean', b'Scholia'])


def apply_indexed_bundle(directory, current, supplier, digest, *, release, manifest, inventory, lean_revision):
    """Replace reading views only, against the exact base release and receipt."""
    path = supplier / 'receipt.json'
    raw = path.read_bytes()
    if not HEX64.fullmatch(digest) or sha(raw) != digest:
        raise ValueError('indexed reading-copy supplier receipt hash differs')
    payload = json.loads(raw)
    expected = {'format': 'paperprinter-indexed-browse-v1', 'source_release': release,
                'manifest_sha256': manifest, 'author_inventory_sha256': inventory,
                'lean_revision': lean_revision}
    if any(payload.get(key) != value for key, value in expected.items()):
        raise ValueError('indexed reading-copy supplier refers to different release inputs')
    supplied = payload['browse']
    needs_table = {page for page, item in current.items()
                   if item['kind'] == 'printer' or item.get('recovered', {}).get('alignment_sha256')}
    if set(supplied) != needs_table:
        raise ValueError('indexed supplier must cover every printer-only and recovered source-range view')
    verify(supplier / 'browse', supplied, needs_table)
    updates = {}
    for page, meta in sorted(supplied.items()):
        old = current[page]
        table = meta.get('declaration_table', {})
        if (meta.get('prior_html_sha256') != old['html_sha256'] or meta.get('kind') != old['kind']
                or meta.get('partial') != old.get('partial') or meta.get('recovered') != old.get('recovered')
                or meta.get('mode') != 'mathml' or meta.get('conversion_errors') != 0
                or type(table.get('rows')) is not int or table['rows'] <= 0
                or table.get('archived_lean_revision')
                or not all(HEX64.fullmatch(table.get(key, '')) for key in ('lean_sha256', 'ilean_sha256'))):
            raise ValueError(f'{page}: indexed supplier changes reading-copy authority or has no clean current table')
        if meta.get('source_sha256') != old['source_sha256']:
            provenance = meta.get('supplier', {})
            if (provenance.get('kind') not in ('pinned-producer-render', 'unpromoted-replayed-candidate')
                    or provenance.get('previous_records_sha256') != old['source_sha256']):
                raise ValueError(f'{page}: changed records without a witnessed reading-copy supplier')
        html = (supplier / 'browse' / f'{page}.html').read_bytes()
        if sha(html) != meta['html_sha256'] or not has_standard_columns(html):
            raise ValueError(f'{page}: indexed supplier HTML changed or is not a four-column view')
        updates[page] = (html, meta)
    for page, (html, meta) in updates.items():
        (directory / f'{page}.html').write_bytes(html)
        current[page] = meta
    return {'source_release': release, 'receipt_sha256': digest, 'views': len(updates)}


def verify(directory, rows, pages):
    if set(rows) - set(pages) or {file.name for file in directory.iterdir()} != {f'{page}.html' for page in rows}:
        raise ValueError('browse assets differ from unpublished page set or receipt')
    for page, witness in rows.items():
        file = directory / f'{page}.html'
        if file.is_symlink() or sha(file.read_bytes()) != witness['html_sha256']:
            raise ValueError(f'{page}: browse asset hash differs from receipt')
