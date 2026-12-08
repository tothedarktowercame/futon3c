#!/usr/bin/env python3
"""M-pattern-donkey R13: a listing from which a session's story can be told.

Blind: each frame is matched by words to every M-/E- document (as
which_mission_docs.py), the labels are smoothed over SMOOTH frames, runs of
one label become segments, and for each segment the operator's sentences
nearest the matched document are printed with their frame numbers. The clock
is printed beside each segment for comparison and never used.

usage: session_story.py <session-id-prefix> [--smooth S] [--per-seg K]
"""
import collections, glob, math, os, re, sys
from session_cascade import load
from match_rows import words

HOME = os.path.expanduser('~/code/')


def main():
    session = sys.argv[1]
    S = int(sys.argv[sys.argv.index('--smooth') + 1]) if '--smooth' in sys.argv else 9
    K = int(sys.argv[sys.argv.index('--per-seg') + 1]) if '--per-seg' in sys.argv else 4
    W = 2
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
    df = collections.Counter(w for d in cdocs for w in set(d))
    N = len(cdocs)

    def vec(ws):
        tf = collections.Counter(ws)
        v = {w: (1 + math.log(c)) * math.log(N / df[w]) for w, c in tf.items() if df.get(w)}
        n = math.sqrt(sum(x * x for x in v.values())) or 1.0
        return {w: x / n for w, x in v.items()}

    cv = {n: vec(d) for n, d in zip(names, cdocs)}
    inv = collections.defaultdict(list)
    for n, v in cv.items():
        for w, x in v.items():
            inv[w].append((n, x))

    def top(v):
        acc = collections.defaultdict(float)
        for w, x in v.items():
            for n, y in inv.get(w, ()):
                acc[n] += x * y
        return max(acc.items(), key=lambda t: t[1])[0] if acc else None

    raw = [top(vec(words(' '.join(ftxt[max(0, i - W): i + W + 1])))) for i in range(len(recs))]
    h = S // 2
    lab = [collections.Counter(x for x in raw[max(0, i - h): i + h + 1] if x).most_common(1)[0][0]
           for i in range(len(recs))]
    seg = []
    for i, l in enumerate(lab):
        if seg and seg[-1][0] == l:
            seg[-1][2] = i
        else:
            seg.append([l, i, i])
    ck = lambda d: d.get('clocked_target') or d.get('mission_id') or d.get('clocked_excursion') or d.get('excursion_id')
    print(f'Session {session}: {len(recs)} operator frames, {recs[0]["created_at"][:10]} to {recs[-1]["created_at"][:10]}.\n')
    for l, a, b in seg:
        clock = collections.Counter(ck(recs[i]) or '(none)' for i in range(a, b + 1))
        head = re.sub(r'\s+', ' ', cands[l][1][:160]).lstrip('# ')
        print(f'## Frames {a + 1}-{b + 1}, {recs[a]["created_at"][:10]} to {recs[b]["created_at"][:10]}: nearest document {l}')
        print(f'Document title: {head.split("**")[0].strip()}')
        print('Clock on the records: ' + ', '.join(f'{k} ×{v}' for k, v in clock.most_common(3)) + '\n')
        sents = []
        for i in range(a, b + 1):
            for sent in re.split(r'(?<=[.!?])\s+|\n+', recs[i].get('source_text') or ''):
                if 8 <= len(sent.split()) <= 60:
                    s = sum(x * cv[l].get(w, 0.0) for w, x in vec(words(sent)).items())
                    sents.append((s, i + 1, sent.strip()))
        seen = set()
        for s, n, sent in sorted(sents, reverse=True):
            if n in seen:
                continue
            seen.add(n)
            print(f'> frame {n}: "{sent}"')
            if len(seen) >= K:
                break
        print()


if __name__ == '__main__':
    main()
