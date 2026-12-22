# K10 pattern-recall child room

This child finds the newest recorded Joe → codex-13 operator turn carrying a
`Prompt: pattern ~...` retrieval header. It resolves that pattern to the real
FUTON pattern library, hashes the source, counts the current library, and runs
the production `futon3c.xiang.lu-rerank/check-picks` quote gate.

The planted control offers one absent quote, one quote shorter than five
words, then one seven-word verbatim quote. The production checker must drop
the first two and retain the third at rank 1.

The room's claim is deliberately narrow: a recorded past pattern reached a
current visible prompt through grounded retrieval. It does not claim that
minus40, 狗, or every memory facility participates in this edge.

Run:

```sh
cd /home/joe/hazel
python3 demo/k10_pattern_recall_observe.py 2>/tmp/k10-cert.json |
  OPAMSWITCH=hazel-5.2 opam exec -- \
  ./hazel headless-session - demo/k10-pattern-recall-look.ndjson
```
