#!/usr/bin/env python3
"""M-pattern-donkey R13: blind identification of the mission a turn belongs to,
scored against the clock where the turn records carry one.

Candidates: every M-*.md / E-*.md under ~/code/*/holes (requisition stubs
E-kimi-task-*, E-giraffe-read-* excluded), each as one document. A frame is
Joe's words plus the reply, with WINDOW neighbouring frames on each side.
TF-IDF cosine, no model. The clock is never read by the matcher.

usage: which_mission_docs.py <session-id-prefix> [--window W]
"""
import collections, glob, math, os, re, sys
from session_cascade import load
from match_rows import words

HOME = os.path.expanduser('~/code/')


def main():
    session = sys.argv[1]
    W = int(sys.argv[sys.argv.index('--window') + 1]) if '--window' in sys.argv else 2
    recs = load(session)
    cands = {}
    for f in glob.glob(HOME + '*/holes/**/*.md', recursive=True):
        name = os.path.basename(f)[:-3]
        if not re.match(r'^[ME]-', name) or re.match(r'^E-(kimi-task|giraffe-read)-', name) or '/labs/' in f:
            continue
        try:
            text = open(f, encoding='utf-8', errors='ignore').read()
        except OSError:
            continue
        if name not in cands or len(text) > len(cands[name][1]):
            cands[name] = (f[len(HOME):], text)
    names = sorted(cands)
    cdocs = [words(cands[n][1][:40000]) for n in names]
    ftxt = [(d.get('source_text') or '') + ' ' + (d.get('reply_text') or '') for d in recs]
    fdocs = [words(' '.join(ftxt[max(0, i - W): i + W + 1])) for i in range(len(recs))]
    df = collections.Counter(w for d in cdocs for w in set(d))
    N = len(cdocs)

    def vec(ws):
        tf = collections.Counter(ws)
        v = {w: (1 + math.log(c)) * math.log(N / df[w]) for w, c in tf.items() if df.get(w)}
        n = math.sqrt(sum(x * x for x in v.values())) or 1.0
        return {w: x / n for w, x in v.items()}

    cv = [vec(d) for d in cdocs]
    inv = collections.defaultdict(list)
    for i, v in enumerate(cv):
        for w, x in v.items():
            inv[w].append((i, x))

    def rank(v, k=5):
        acc = collections.defaultdict(float)
        for w, x in v.items():
            for i, y in inv.get(w, ()):
                acc[i] += x * y
        return [(names[i], s) for i, s in sorted(acc.items(), key=lambda t: -t[1])[:k]]

    ck = lambda d: d.get('clocked_target') or d.get('mission_id') or d.get('clocked_excursion') or d.get('excursion_id')
    pred = [rank(vec(d)) for d in fdocs]
    clocked = [(i, ck(d)) for i, d in enumerate(recs) if ck(d)]
    in_cands = [(i, c) for i, c in clocked if c in cands]
    top1 = sum(1 for i, c in in_cands if pred[i] and pred[i][0][0] == c)
    top5 = sum(1 for i, c in in_cands if c in [p[0] for p in pred[i]])
    print(f'# Blind mission identification for session {session}, scored against the clock\n')
    print(f'{len(recs)} frames; {len(names)} candidate missions and excursions; window ±{W} frames.\n')
    print(f'Frames carrying a clock: {len(clocked)}; of those whose clocked file is a candidate ({len(in_cands)}): '
          f'nearest document is the clocked one in {top1} ({100 * top1 // max(1, len(in_cands))}%), '
          f'clocked one is among the nearest five in {top5} ({100 * top5 // max(1, len(in_cands))}%). '
          f'Chance for the nearest is 1 in {len(names)}.\n')
    # segments
    seg = []
    for i, d in enumerate(recs):
        c = ck(d)
        if seg and seg[-1][0] == c:
            seg[-1][2] = i
        else:
            seg.append([c, i, i])
    print('## Segments by clock, with the matcher\'s majority reading\n')
    print('| Frames | Dates | Clock on record | Matcher\'s top three (share of frames) | Agree |')
    print('|---|---|---|---|---|')
    agree = total = 0
    for c, a, b in seg:
        votes = collections.Counter(pred[i][0][0] for i in range(a, b + 1) if pred[i])
        n = b - a + 1
        tops = ', '.join(f'{k} {100 * v // n}%' for k, v in votes.most_common(3))
        ok = ''
        if c:
            total += 1
            hit = votes and votes.most_common(1)[0][0] == c
            agree += bool(hit)
            ok = 'yes' if hit else ('in top 3' if c in [k for k, _ in votes.most_common(3)] else 'no')
        print(f'| {a + 1}-{b + 1} | {recs[a]["created_at"][5:10]} to {recs[b]["created_at"][5:10]} | {c or "(none)"} | {tops} | {ok} |')
    print(f'\nClocked segments where the matcher\'s majority is the clocked mission: {agree} of {total}.')


if __name__ == '__main__':
    main()
