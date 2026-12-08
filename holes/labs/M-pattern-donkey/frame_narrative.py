#!/usr/bin/env python3
"""Pilot (M-pattern-donkey R10): the narrative layer, text-first.

For chosen frames of a session, start from the words actually said and list,
for each quoted span, which part of which pattern 馬 read it as: the double
square seen from the text side. Then what was proposed and found no words,
what the agent answered, and which of the frame's words a later frame's
pattern was read onto. Everything printed is on the turn records; no model
is called and no sentence is composed beyond fixed connectives.

usage: frame_narrative.py <session-id-prefix> <frame> [<frame> ...]
"""
import collections, re, sys
from session_cascade import load, pattern_parts, grams, PARTS

LABEL = dict(PARTS)


def flat(s, n):
    s = re.sub(r'\s+', ' ', s or '').strip()
    return s if len(s) <= n else s[:n].rstrip() + '…'


def main():
    session, frames = sys.argv[1], [int(x) for x in sys.argv[2:]]
    recs = load(session)
    fr = {d['_id']: i for i, d in enumerate(recs, 1)}
    # every non-void chain map in the session: where it was read, what it says
    maps = []
    voids = collections.defaultdict(list)
    for d in recs:
        for p in (d.get('pattern_verdicts') or {}).get('patterns', []):
            pid = p['pattern'].lstrip('~')
            for part, v in (p.get('chain') or {}).items():
                if v.get('element') and v.get('quote'):
                    maps.append({'read_at': fr[d['_id']], 'pattern': pid, 'part': part,
                                 'frame': fr.get(v.get('turn')), 'who': v.get('who'),
                                 'quote': v['quote'], 'element': v['element']})
                elif p.get('status') in ('occurrence', 'partial'):
                    why = v.get('why') if v.get('why') not in ('void', None) else None
                    att = (v.get('attempt') or {}).get('why')
                    voids[fr[d['_id']]].append((pid, part, att or why or 'no words found'))
    seen = set()
    for f in frames:
        d = recs[f - 1]
        print(f'## Frame {f}\n')
        for who, text, speaker in (('operator', d.get('source_text') or '', 'Joe said'),
                                   ('reply', d.get('reply_text') or '', 'The agent replied')):
            here = [m for m in maps if m['frame'] == f and m['who'] == who]
            # group maps whose quotes share four words: one span of text
            spans = []
            for m in here:
                key = (m['pattern'], m['part'])
                for s in spans:
                    if grams(s['quote'], 4) & grams(m['quote'], 4):
                        if key not in s['keys']:
                            s['maps'].append(m); s['keys'].add(key)
                        if len(m['quote']) > len(s['quote']):
                            s['quote'] = m['quote']
                        break
                else:
                    spans.append({'quote': m['quote'], 'maps': [m], 'keys': {key}})
            spans.sort(key=lambda s: (text.find(s['quote'][:40]) if text.find(s['quote'][:40]) >= 0 else 10**9))
            if not spans:
                continue
            print(f'**{speaker}:**\n')
            for s in spans:
                print(f'> "{flat(s["quote"], 220)}"\n')
                for m in sorted(s['maps'], key=lambda m: (m['read_at'], m['pattern'])):
                    ptxt = flat(pattern_parts(m['pattern']).get(LABEL[m['part']], ''), 120)
                    later = '' if m['read_at'] == f else f' *(read back from frame {m["read_at"]})*'
                    print(f'- the **{LABEL[m["part"]]}** of `{m["pattern"]}`{later}')
                    print(f'  - pattern: {ptxt}')
                    print(f'  - here: {flat(m["element"], 200)}')
                print()
        if voids.get(f):
            print('**Parts of this frame\'s patterns that found no words:**\n')
            for pid, part, why in voids[f]:
                k = (pid, part)
                if k in seen:
                    continue
                seen.add(k)
                print(f'- the {LABEL[part]} of `{pid}`: {flat(why, 170)}')
            print()
        use = d.get('pattern_use') or {}
        if use.get('source') == 'line':
            print(f'**The agent was shown `{use["pattern"]}` and answered {use["outcome"]}:** {flat(use.get("text"), 260)}\n')
        elif use:
            print(f'**The agent was shown `{use.get("pattern")}`; no answer in the fixed form ({use.get("source")}).**\n')
        # corners: one pattern's THEN and another's input on the same words
        here = [m for m in maps if m['frame'] == f]
        links = []
        for t in here:
            for n in here:
                if (t['part'] == 'B' and n['part'] in ('I1', 'I2', 'G') and t['pattern'] != n['pattern']
                        and t['who'] == n['who'] and grams(t['quote'], 4) & grams(n['quote'], 4)):
                    links.append((t['pattern'], n['pattern'], LABEL[n['part']], t['quote']))
        if links:
            print('**One pattern\'s outcome is another\'s condition (a corner):**\n')
            for a, b, part, q in dict.fromkeys(links):
                print(f'- the words `{a}` reads as its THEN ("{flat(q, 90)}") are what `{b}` reads as its {part}')
            print()

if __name__ == '__main__':
    main()
