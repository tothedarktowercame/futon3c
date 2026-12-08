#!/usr/bin/env python3
"""M-pattern-donkey R12: match a session's logged turns to a mission's rows.

Two sources describe the same work: the turn records of a session (each
pattern 馬 found there as a double square, with the agent's answer) and the
mission file's checkbox rows. This matches them by words alone (TF-IDF cosine,
no model): each frame to rows, and each pattern's matched words to rows, and
prints the result row by row in the War Machine's recruitment shape
(row, patterns, because = the verbatim quote).

usage: match_rows.py <session-id-prefix> <mission.md> [--json FILE]
"""
import collections, json, math, re, sys
from session_cascade import load

STOP = set('''a an the of to in on for and or but with without that this these those is are was were be been it its as at by
from not no if then so than which who what when where how why can could would should may might will shall do does did
has have had i you we they he she my your our their one two each any all more most less such only also into over
per out up about between after before against under again there here just now new use used using turn turns pattern
patterns agent agents operator joe'''.split())


def words(t):
    return [w for w in re.findall(r"[a-z][a-z0-9'-]+", t.lower()) if w not in STOP and len(w) > 2]


def rows_of(path):
    out = []
    for line in open(path, encoding='utf-8'):
        m = re.match(r'^- \[( |x)\] \*\*(C\d+b?) ([^*]+?)\.?\*\*\s*(.*)$', line)
        if m:
            out.append({'id': m.group(2), 'title': m.group(3).strip(), 'text': m.group(4).strip(),
                        'done': m.group(1) == 'x'})
    return out


def main():
    session, mission = sys.argv[1], sys.argv[2]
    jout = sys.argv[sys.argv.index('--json') + 1] if '--json' in sys.argv else None
    recs = load(session)
    rows = rows_of(mission)
    fr = {d['_id']: i for i, d in enumerate(recs, 1)}
    frames = [{'n': i, 'text': (d.get('source_text') or '') + ' ' + (d.get('reply_text') or '')}
              for i, d in enumerate(recs, 1)]
    pats = collections.OrderedDict()
    for d in recs:
        use = d.get('pattern_use') or {}
        for p in (d.get('pattern_verdicts') or {}).get('patterns', []):
            if p.get('status') not in ('occurrence', 'partial'):
                continue
            pid = p['pattern'].lstrip('~')
            n = pats.setdefault(pid, {'id': pid, 'status': p['status'], 'maps': [], 'use': None, 'frames': set()})
            if p['status'] == 'occurrence':
                n['status'] = 'occurrence'
            for part, v in (p.get('chain') or {}).items():
                if v.get('element') and v.get('quote'):
                    n['maps'].append({'part': part, 'quote': str(v['quote']), 'element': v['element'] if isinstance(v['element'], str) else json.dumps(v['element'], ensure_ascii=False),
                                      'who': v.get('who'), 'frame': fr.get(v.get('turn'))})
                    n['frames'].add(fr.get(v.get('turn')))
        if use.get('source') == 'line' and use.get('pattern') in pats:
            pats[use['pattern']]['use'] = (fr[d['_id']], use['outcome'])
    docs = [words(r['title'] + ' ' + r['text']) for r in rows] + [words(f['text']) for f in frames] \
        + [words(' '.join(m['quote'] + ' ' + m['element'] for m in p['maps'])) for p in pats.values()]
    df = collections.Counter(w for d in docs for w in set(d))
    N = len(docs)

    def vec(ws):
        tf = collections.Counter(ws)
        v = {w: (1 + math.log(c)) * math.log(N / df[w]) for w, c in tf.items() if df.get(w)}
        norm = math.sqrt(sum(x * x for x in v.values())) or 1.0
        return {w: x / norm for w, x in v.items()}

    def cos(a, b):
        shared = set(a) & set(b)
        return sum(a[w] * b[w] for w in shared), sorted(shared, key=lambda w: -a[w] * b[w])[:5]

    rv = [vec(d) for d in docs[:len(rows)]]
    fv = [vec(d) for d in docs[len(rows):len(rows) + len(frames)]]
    pv = [vec(d) for d in docs[len(rows) + len(frames):]]

    # frame -> best row (the want the turn worked on, read from words)
    frame_row = {}
    for f, v in zip(frames, fv):
        scored = sorted(((cos(v, r)[0], i) for i, r in enumerate(rv)), reverse=True)
        (s1, i1), (s2, _) = scored[0], scored[1]
        frame_row[f['n']] = (rows[i1]['id'], round(s1, 3), round(s1 - s2, 3), cos(v, rv[i1])[1])
    # pattern -> rows above a floor
    floor = 0.06
    recruit = collections.defaultdict(list)
    unplaced = []
    for p, v in zip(pats.values(), pv):
        scored = sorted(((cos(v, r), i) for i, r in enumerate(rv)), key=lambda x: -x[0][0])
        (s, shared), i = scored[0]
        if s < floor:
            unplaced.append(p['id'])
            continue
        best = max(p['maps'], key=lambda m: len(set(words(m['quote'] + ' ' + m['element'])) & set(rv[i])))
        recruit[rows[i]['id']].append({'pattern': p['id'], 'judgement': p['status'], 'score': round(s, 3),
                                       'shared': shared, 'because': best['quote'], 'who': best['who'],
                                       'frame': best['frame'], 'part': best['part'], 'use': p['use']})
    print(f'# {mission.split("/")[-1]} rows matched to session {session}\n')
    print(f'{len(rows)} rows; {len(frames)} frames; {len(pats)} patterns 馬 found; '
          f'{sum(len(v) for v in recruit.values())} placed on a row, {len(unplaced)} below the floor ({floor}).\n')
    print('## Which row each frame worked on, by words\n')
    print('| Frame | Row | cosine | margin over next | shared words |')
    print('|---|---|---|---|---|')
    for n, (rid, s, margin, shared) in frame_row.items():
        print(f'| {n} | {rid if s >= floor else "(none above floor)"} | {s} | {margin} | {", ".join(shared)} |')
    print('\n## Row by row\n')
    out = []
    for r in rows:
        fs = [n for n, (rid, s, _, _) in frame_row.items() if rid == r['id'] and s >= floor]
        print(f'### {r["id"]} {r["title"]}\n\n{r["text"][:260]}\n')
        print(f'Frames whose words are nearest this row: {", ".join(map(str, fs)) or "none"}\n')
        want = {'row': r['id'], 'text': r['title'] + '. ' + r['text'], 'frames': fs, 'said': [], 'recruited': []}
        ri = rows.index(r)
        for n in fs:
            d = recs[n - 1]
            for who, text in (('Joe', d.get('source_text') or ''), ('agent', d.get('reply_text') or '')):
                sents = [x.strip() for x in re.split(r'(?<=[.!?])\s+|\n+', text) if len(x.split()) >= 6]
                if not sents:
                    continue
                best = max(sents, key=lambda x: cos(vec(words(x)), rv[ri])[0])
                if cos(vec(words(best)), rv[ri])[0] > 0:
                    print(f'- frame {n}, {who}: "{best[:300]}"')
                    want['said'].append({'frame': n, 'who': who, 'words': best})
        if fs:
            print()
        for e in sorted(recruit.get(r['id'], []), key=lambda e: -e['score']):
            use = f'agent at frame {e["use"][0]}: {e["use"][1]}' if e['use'] else 'not answered by the agent'
            print(f'- `{e["pattern"]}` (馬: {e["judgement"]}; {use}; cosine {e["score"]}; shared: {", ".join(e["shared"])})')
            print(f'  - because ({e["who"]}, frame {e["frame"]}, as its {e["part"]}): "{e["because"][:200]}"')
            want['recruited'].append({'pattern': e['pattern'], 'judgement': e['judgement'], 'because': e['because'],
                                      'because-source': {'who': e['who'], 'frame': e['frame'], 'part': e['part']},
                                      'use': e['use'], 'match': {'cosine': e['score'], 'shared': e['shared']}})
        if not recruit.get(r['id']):
            print('- no pattern placed here')
        print()
        out.append(want)
    print('## Patterns found in the session and placed on no row\n')
    print(', '.join(f'`{p}`' for p in unplaced) or 'none')
    if jout:
        json.dump({'schema': 'session-recruitment-sketch', 'session': session, 'mission': mission, 'wants': out,
                   'unplaced': unplaced}, open(jout, 'w'), ensure_ascii=False, indent=1)


if __name__ == '__main__':
    main()
