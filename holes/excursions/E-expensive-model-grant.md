# E-expensive-model-grant — Joe's sign-off before Astra or Fable runs

**Status:** OPEN (claude-17, from 2026-12-13).

## Why

On 2026-12-12/13 codex-20 ran `gpt-6.2-astra` and used 479M tokens, against 1,259M for all
Sol seats together; at the September astra/sol quota ratio (about 3x) that is roughly half of the
Codex quota spent in those two days, mostly on page repairs the run did not need. claude-10 ran
`claude-fable-5-2` as a helper. Joe had both reaped. Joe (2026-12-13): Astra is "insanely
overpriced for what you get"; he may use it, but only on his own sign-off, not on an
agent-supplied line like the Kimi requisition.

## Design (Joe, 2026-12-13)

- **One grant per dispatcher session, revocable.** No per-model, per-requisition or per-job
  scopes. Joe grants a session (agent id + session id); while the grant is live, jobs that
  session dispatches may run on expensive models. Joe can revoke it at any time.
- **Signed in Emacs with a password no agent knows.** `read-passwd`, checked by Agency against a
  slow hash (scrypt/argon2). The hash file should be root-owned and read-only.
- **Checked in Agency's invoke path**, on the job's *effective* model (including a seat with no
  model whose CLI default is expensive). Expensive = `*-astra`, `claude-fable-*`. A job on an
  expensive model whose caller session has no live grant fails at once, with a message saying to
  ask Joe. Anonymous callers (`http-caller`) never hold a grant.
- **Audit:** grants, revocations and every job run under a grant are logged.

Known limit: every agent runs as user `joe`, so the gate stops accidents and makes bypass visible;
it does not stop an agent that edits the gate.

## Steps

1. Discovery (read only): where each seat type resolves its effective model, and where one check
   in the invoke path would see caller session + effective model for every route.
2. Agency check + grant store + audit log, with tests (constructed bad case: Astra job from an
   ungranted session is refused; same job after grant runs; after revoke refused again).
3. Emacs command `futon-grant-expensive` / revoke, password via `read-passwd`.

## Log

- 2026-12-13: excursion opened. Step 1 (discovery) dispatched to kimi-1, job `invoke-1797126879168-52792-e6f056b6`; Codex quota is at ~80% for the week, so Kimi first.
- 2026-12-13: step 1 returned (kimi-1): one check point, `run-invoke-job-body!` (http.clj ~6365), which every bell, whistle and /invoke reaches; jobs record only the self-declared `:caller`, so the caller's session is resolved live from the registry. Verified at the cited lines (claude-17). Step 2 split: 2a = grant ns + hook + tests (kimi-1, job `invoke-1797127095889-52806-252edb36`); 2b = HTTP grant/revoke + password hash + set-password CLI; 3 = Emacs.
- 2026-12-13: step 2a landed (kimi-1 `3b4fedab5`; 10 tests, hook removal control fails as it should). Review (claude-17) found two fail-open cases and fixed them in `a32f45280`: a payload `:model` masked a Claude seat's registered Fable model (Claude invoke-fns drop per-call models), and a Codex seat whose config names no model ran unchecked although the CLI built-in default has been astra. Each new test fails with its fix removed; 12 tests green. Not live yet: http.clj holds another lane's uncommitted invoke-stream edits, so it is not reloaded until those are committed. Step 2b dispatched to kimi-1.
- 2026-12-13: step 2b landed (kimi-1 `698f46a7f`): PBKDF2 hash (210k iterations, salted, constant-time compare), set-password CLI (console only), POST grant / POST revoke / GET list, 20 tests. Review (claude-17): the password never reaches a response or the audit log (test asserts it), a missing hash refuses every grant, revoke needs no password. One defect, fixed in `db3100671`: the hash lived in ~/storage, which every agent can write as user `joe`, so an agent could swap in a hash of its own password; root-owning the file does not help while the directory is writable. The gate now reads `/etc/futon3c/expensive-grant/password.edn`; set-password stages the hash and prints the `sudo install` line. New test plants a hash in the grants dir and checks the grant is still refused (fails 3 assertions with the old path). Still not live: http.clj's foreign hunks are uncommitted. Step 3 (Emacs) dispatched to kimi-1, job `invoke-1797128317186-52841-ec895bd1`, park `park-96bcec33`.
- 2026-12-13: **gate live.** At Joe's word, the other lane's uncommitted invoke-stream hunks were committed (`59cb26c54`; http-test shows the same pre-existing ledger/timing failures as a clean HEAD worktree, none new). Reloaded expensive-grant and http from master. The grant routes had been added to make-handler's startup closure, which a reload cannot reach; moved to `extra-routes` (`02bf941e1`). Live probes: GET lists `[]`; POST with no hash installed → 403 `no-password-set`, audited. In-JVM `check-job`: a bell from claude-17 to claude-1 (Fable) and an astra payload to codex-17 are refused; a plain bell to codex-17 (Sol) passes. Expensive seats on the roster now: claude-1, -4, -15, -27, -33 (all Fable). Joe typing into a seat's own REPL buffer goes through invoke-stream, which does not reach the gate; only bells, whistles and /invoke jobs do. No grant can be given until Joe runs set-password and installs the hash under /etc.
- 2026-12-13: step 3 landed (kimi-1 `bdd5f69bd`): `emacs/futon-expensive-grant.el` with `futon-grant-expensive` / `futon-revoke-expensive`, ERT 3/3. Review (claude-17): every request goes through `futon-url-retrieve`; the password comes only from `read-passwd`, is `clear-string`-wiped once the body is built, and the body is wiped in the callback; ERT pins both wipes (kimi-1's removal control failed them once a stale .elc was deleted) and that a bad-password message never contains the password. One fix, `5fb2d2fa8`: the prompts run in url.el's sentinel, where quitting is inhibited, so C-g could not cancel them; now bound `inhibit-quit` nil. Live batch smoke: roster fetch 200 (102 ids); revoke reports no live grants. Remaining: Joe runs set-password, installs the hash under /etc, loads the .el.
