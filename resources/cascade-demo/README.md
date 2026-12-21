# Cascade Live demo bundle

Every file here is DEMO content. Recalibrate and rewrite it locally before use.
Zone never reads this directory, and the runtime has no fallback to it.

- `A.edn` contains placeholder likelihood rows.
- `benefits-v1/seed.edn` contains invented benefit cards.
- `records/demo.jsonl` contains invented observations about those benefits.
- `capability-load/demo.edn` is a dry-run input for `futon3c.arxana.cascade-loader`;
  this bundle does not load it.

From the futon3c checkout, point Cascade Live at the bundle explicitly:

```sh
FUTON_CASCADE_LIVE_ROOT=$PWD/resources/cascade-demo
```
