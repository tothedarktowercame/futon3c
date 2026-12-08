#!/usr/bin/env python3
"""M-pattern-donkey R13: blind reconstruction of what a session is about.

Every mission or excursion file under ~/code/*/holes with at least three
checkbox rows is a candidate. Each operator frame of the session (Joe's words
plus the reply) is matched by words (TF-IDF cosine, no model) against every
row of every candidate; the frame's vote goes to the file holding its nearest
row. Prints the files by votes, the votes over time in blocks of frames, the
clock the turn records carry, and for the top files the rows most voted for
with the operator sentence nearest each.

usage: which_mission.py <session-id-prefix> [--top N] [--block B]
"""
import collections, glob, math, os, re, sys
from session_cascade import load
from match_rows import words

HOME = os.path.expanduser('~/code/')


def candidates():
    out = []
    files = set(glob.glob(HOME + '*/holes/**/*.md', recursive=True))
    for f in sorted(files):
        if '/labs/' in f or os.path.islink(f):
            continue
        rows = []
        try:
            for line in open(f, encoding='utf-8', errors='ignore'):
                m = re.match(r'^\s*- \[( |x|X)\]\s+(.*)$', line)
                if m and len(m.group(2).split()) >= 5:
                    rows.append((m.group(1) != ' ', m.group(2).strip()))
        except OSError:
            continue
        if len(rows) >= 3:
            out.append((f[len(HOME):], rows))
    return out


def main():
    session = sys.argv[1]
    top = int(sys.argv[sys.argv.index('--top') + 1]) if '--top' in sys.argv else 6
    block = int(sys.argv[sys.argv.index('--block') + 1]) if '--block' in sys.argv else 40
    recs = load(session)
    cands = candidates()
    rows = [(fi, ri, done, text) for fi, (f, rs) in enumerate(cands) for ri, (done, text) in enumerate(rs)]
    rdocs = [words(t) for _, _, _, t in rows]
    fdocs = [words((d.get('source_text') or '') + ' ' + (d.get('reply_text') or '')) for d in recs]
    df = collections.Counter(w for d in rdocs + fdocs for w in set(d))
    N = len(rdocs) + len(fdocs)

    def vec(ws):
        tf = collections.Counter(ws)
        v = {w: (1 + math.log(c)) * math.log(N / df[w]) for w, c in tf.items() if df.get(w)}
        n = math.sqrt(sum(x * x for x in v.values())) or 1.0
        return {w: x / n for w, x in v.items()}

    rv = [vec(d) for d in rdocs]
    inv = collections.defaultdict(list)
    for i, v in enumerate(rv):
        for w, x in v.items():
            inv[w].append((i, x))

    def nearest(v, k=1):
        acc = collections.defaultdict(float)
        for w, x in v.items():
            for i, y in inv.get(w, ()):
                acc[i] += x * y
        return sorted(acc.items(), key=lambda t: -t[1])[:k]

    votes = collections.Counter()
    weight = collections.Counter()
    per_block = collections.defaultdict(collections.Counter)
    row_votes = collections.Counter()
    frame_best = {}
    floor = 0.08
    for n, (d, ws) in enumerate(zip(recs, fdocs), 1):
        best = nearest(vec(ws))
        if not best or best[0][1] < floor:
            per_block[(n - 1) // block]['(no row above floor)'] += 1
            continue
        i, s = best[0]
        fi = rows[i][0]
        votes[fi] += 1
        weight[fi] += s
        per_block[(n - 1) // block][fi] += 1
        row_votes[i] += 1
        frame_best[n] = (i, s)
    print(f'# What session {session} is about, from its turns\n')
    print(f'{len(recs)} operator frames, {recs[0]["created_at"][:10]} to {recs[-1]["created_at"][:10]}; '
          f'{len(cands)} candidate files with {len(rows)} rows; {sum(votes.values())} frames voted, '
          f'{len(recs) - sum(votes.values())} had no row above {floor}.\n')
    clock = collections.Counter((d.get('clocked_target') or d.get('mission_id') or d.get('clocked_excursion')
                                 or d.get('excursion_id') or '(none)') for d in recs)
    print('Clock on the turn records: ' + ', '.join(f'{k} ×{v}' for k, v in clock.most_common(6)) + '\n')
    print('## Files by votes\n')
    print('| Votes | Summed cosine | File | Rows |')
    print('|---:|---:|---|---:|')
    order = [fi for fi, _ in votes.most_common(top)]
    for fi, v in votes.most_common(12):
        print(f'| {v} | {weight[fi]:.1f} | {cands[fi][0]} | {len(cands[fi][1])} |')
    print(f'\n## Votes over time, in blocks of {block} frames\n')
    for b in sorted(per_block):
        lo = b * block + 1
        hi = min(len(recs), (b + 1) * block)
        tops = ', '.join(f'{(cands[k][0].split("/")[-1] if isinstance(k, int) else k)} ×{v}'
                         for k, v in per_block[b].most_common(4))
        print(f'- frames {lo}-{hi} ({recs[lo - 1]["created_at"][:10]}): {tops}')
    print('\n## The most voted rows of the top files, with Joe\'s nearest sentence\n')
    for fi in order[:top]:
        print(f'### {cands[fi][0]}\n')
        mine = [(i, v) for i, v in row_votes.most_common() if rows[i][0] == fi][:5]
        for i, v in mine:
            done, text = rows[i][2], rows[i][3]
            fr = [n for n, (j, s) in frame_best.items() if j == i]
            best_sent, best_s, best_n = '', 0.0, None
            for n in fr:
                for sent in re.split(r'(?<=[.!?])\s+|\n+', recs[n - 1].get('source_text') or ''):
                    if len(sent.split()) < 6:
                        continue
                    s = sum(x * rv[i].get(w, 0.0) for w, x in vec(words(sent)).items())
                    if s > best_s:
                        best_sent, best_s, best_n = sent.strip(), s, n
            print(f'- [{"x" if done else " "}] {text[:200]}  ({v} frames: {", ".join(map(str, fr[:8]))}{"…" if len(fr) > 8 else ""})')
            if best_sent:
                print(f'  - Joe, frame {best_n}: "{best_sent[:260]}"')
        print()


if __name__ == '__main__':
    main()
