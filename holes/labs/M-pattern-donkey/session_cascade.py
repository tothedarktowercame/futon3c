#!/usr/bin/env python3
"""Demo (M-pattern-donkey R9): grow a cascade from one session's patterns.

Input: the operator turn records of one session, in order. Each pattern 馬
found there (occurrence or partial) is a double square: the pattern's four
parts (IF=I1, HOWEVER=I2, BECAUSE=G, THEN=B) and, for each, the situation
element 馬 matched with its verbatim quote, the turn it is in and who said it.

Growth: patterns enter in the order first read. A new pattern attaches to at
most two earlier ones, chosen by  overlap x (1 + degree)^alpha  (preferential
attachment). Overlap is counted on the quoted words only:
  corner  the earlier pattern's THEN quote shares words with one of the new
          pattern's IF / HOWEVER / BECAUSE quotes, in the same turn (weight 2);
  ground  an input quote of each shares words, in the same turn (weight 1).
"Shares words" = a common run of NGRAM words. No model is called.

usage: session_cascade.py <session-id-prefix> [--alpha A] [--ngram N] [--dot FILE]
"""
import argparse, collections, glob, json, os, re

D = os.path.expanduser('~/.emacs-graph/session-turn-analysis/')
LIB = os.path.expanduser('~/code/futon3/library/')
PARTS = [('I1', 'IF'), ('I2', 'HOWEVER'), ('G', 'BECAUSE'), ('B', 'THEN')]


def pattern_parts(pid):
    path = LIB + pid + '.flexiarg'
    out = {}
    if not os.path.isfile(path):
        return out
    cur = None
    for line in open(path, encoding='utf-8', errors='ignore'):
        m = re.match(r'^\s*\+\s*([A-Za-z-]+):\s*(.*)$', line)
        if m:
            cur = m.group(1).upper()
            out.setdefault(cur, m.group(2).strip())
        elif cur and line.strip() and not line.startswith('@') and not line.lstrip().startswith('!'):
            out[cur] = (out[cur] + ' ' + line.strip()).strip()
    return out


def grams(q, n):
    w = re.findall(r'\w+', q.lower())
    return {tuple(w[i:i + n]) for i in range(len(w) - n + 1)}


def load(session):
    recs = []
    for f in glob.glob(D + 'turn-*.json'):
        if f.count('.json') > 1:
            continue
        try:
            d = json.load(open(f))
        except Exception:
            continue
        if d.get('session_id', '').startswith(session) and d.get('origin', 'operator') == 'operator':
            d['_id'] = os.path.basename(f)[:-5]
            recs.append(d)
    recs.sort(key=lambda d: d['created_at'])
    return recs


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('session')
    ap.add_argument('--alpha', type=float, default=1.0)
    ap.add_argument('--ngram', type=int, default=4)
    ap.add_argument('--dot')
    a = ap.parse_args()
    recs = load(a.session)
    frame = {d['_id']: i for i, d in enumerate(recs, 1)}
    nodes = collections.OrderedDict()   # pid -> node
    for d in recs:
        use = d.get('pattern_use') or {}
        shown = None
        rs = [r for r in d.get('proposed_patterns') or [] if r.get('patterns')]
        if rs:
            shown = rs[-1]['patterns'][0].lstrip('~')
        for p in (d.get('pattern_verdicts') or {}).get('patterns', []):
            if p.get('status') not in ('occurrence', 'partial'):
                continue
            pid = p['pattern'].lstrip('~')
            maps = {}
            for scope in ('chain', 'turn'):
                for part, v in (p.get(scope) or {}).items():
                    if v.get('element') and v.get('quote') and part not in maps:
                        maps[part] = {'element': v['element'], 'quote': v['quote'],
                                      'turn': v.get('turn'), 'who': v.get('who')}
            if not maps:
                continue
            n = nodes.get(pid)
            if n is None:
                n = nodes[pid] = {'id': pid, 'first': frame[d['_id']], 'maps': maps,
                                  'status': p['status'], 'reads': 0, 'shown': [], 'use': []}
            n['reads'] += 1
            if shown == pid:
                n['shown'].append(frame[d['_id']])
                if use.get('source') == 'line' and use.get('pattern') == pid:
                    n['use'].append((frame[d['_id']], use['outcome']))
    order = list(nodes)
    deg = collections.Counter()
    edges = []   # (parent, child, kind, quote, frame)
    parents = collections.defaultdict(list)

    def overlap(new, old):
        best = (0, None)
        for kind, w, olds, news in (('corner', 2, ['B'], ['I1', 'I2', 'G']),
                                    ('ground', 1, ['I1', 'I2', 'G'], ['I1', 'I2', 'G'])):
            for op in olds:
                om = old['maps'].get(op)
                if not om:
                    continue
                for np_ in news:
                    nm = new['maps'].get(np_)
                    if not nm or nm['turn'] != om['turn']:
                        continue
                    common = grams(om['quote'], a.ngram) & grams(nm['quote'], a.ngram)
                    if common and w > best[0]:
                        words = ' '.join(max(common, key=len))
                        best = (w, (kind, op, np_, words, om['turn']))
        return best

    for i, pid in enumerate(order):
        new = nodes[pid]
        cands = []
        for q in order[:i]:
            w, how = overlap(new, nodes[q])
            if w:
                cands.append((w * (1 + deg[q]) ** a.alpha, q, how))
        cands.sort(key=lambda c: -c[0])
        for score, q, (kind, op, np_, words, turn) in cands[:2]:
            edges.append((q, pid, kind, op, np_, words, frame.get(turn, '?'), round(score, 1)))
            parents[pid].append(q)
            deg[q] += 1
            deg[pid] += 1

    # ---- shape
    anc = {}
    def ancestors(x):
        if x not in anc:
            s = set()
            for p in parents[x]:
                s |= {p} | ancestors(p)
            anc[x] = s
        return anc[x]
    for x in order:
        ancestors(x)
    roots = [x for x in order if not parents[x]]
    attached = [x for x in order if parents[x] or deg[x]]
    joins = [x for x in order if len(parents[x]) == 2]
    no_meet = 0
    pairs = 0
    for i, x in enumerate(attached):
        for y in attached[i + 1:]:
            common = (anc[x] | {x}) & (anc[y] | {y})
            if not common:
                continue
            pairs += 1
            tops = [c for c in common if not any(c in anc[o] for o in common if o != c)]
            if len(tops) != 1:
                no_meet += 1

    print(f'# Session cascade demo: session {a.session}\n')
    print(f'{len(recs)} operator turns; {len(nodes)} patterns 馬 found at least once; '
          f'{len(attached)} attached into the structure by {len(edges)} edges '
          f'({sum(1 for e in edges if e[2]=="corner")} corner, {sum(1 for e in edges if e[2]=="ground")} ground); '
          f'{len(joins)} patterns with two parents; '
          f'{len(nodes)-len(attached)} unattached.')
    print(f'Shape check: of {pairs} pairs with a common ancestor, {pairs-no_meet} have a single greatest one '
          f'({"a meet-semilattice on those pairs" if no_meet == 0 else str(no_meet) + " do not, so it is a DAG and not yet a semilattice"}).\n')
    print('## Edges, in the order they formed\n')
    print('| Frame | Earlier pattern | part | → | Later pattern | part | kind | shared words |')
    print('|---|---|---|---|---|---|---|---|')
    for q, pid, kind, op, np_, words, fr, score in edges:
        print(f'| {fr} | {q} | {dict(PARTS)[op]} | → | {pid} | {dict(PARTS)[np_]} | {kind} | "{words}" |')
    print('\n## The attached patterns as double squares, in order\n')
    for pid in order:
        if pid not in attached:
            continue
        n = nodes[pid]
        pp = pattern_parts(pid)
        use = ', '.join(f'frame {f}: {o}' for f, o in n['use']) or ('shown, no answer on record' if n['shown'] else 'not shown to the agent')
        print(f'### {pid}  (first read at frame {n["first"]}; 馬: {n["status"]}; agent: {use})')
        if parents[pid]:
            print('attached to: ' + ', '.join(parents[pid]))
        print('\n| Part | Pattern says | Situation (馬) | Words | Who, frame |')
        print('|---|---|---|---|---|')
        for part, label in PARTS:
            m = n['maps'].get(part)
            ptxt = re.sub(r'\s+', ' ', pp.get(label, ''))[:110]
            if m:
                print(f'| {label} | {ptxt} | {m["element"][:130]} | "{m["quote"][:90]}" | {m["who"]}, {frame.get(m["turn"], "?")} |')
            else:
                print(f'| {label} | {ptxt} | (no match) | | |')
        print()
    if a.dot:
        with open(a.dot, 'w') as f:
            f.write('digraph G { rankdir=TB; node [shape=box,fontsize=10];\n')
            for pid in attached:
                n = nodes[pid]
                col = 'lightblue' if n['use'] else ('white' if not n['shown'] else 'lightyellow')
                f.write(f'  "{pid}" [label="{pid}\\nframe {n["first"]}", style=filled, fillcolor={col}];\n')
            for q, pid, kind, op, np_, words, fr, score in edges:
                f.write(f'  "{q}" -> "{pid}" [label="{words[:28]}", fontsize=8, style={"solid" if kind=="corner" else "dashed"}];\n')
            f.write('}\n')


if __name__ == '__main__':
    main()
