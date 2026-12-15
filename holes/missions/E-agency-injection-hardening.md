# E-agency-injection-hardening: one recipient thread, one active writer

**Status:** OPEN — live regression recorded; diagnosis and repair not started

**Date:** 2026-12-15  
**Owner:** Agency / Codex turn injection  
**Related excursion:**
[`E-agency-turn-hardening.md`](../excursions/E-agency-turn-hardening.md)

## Trigger

Joe observed a previously unseen Codex error at lines 205--207 of
`*codex-repl:codex-33*`. The rendered error was:

```text
failed to initialize thread persistence: thread-store conflict:
thread 01a276fc-b880-7303-9e45-28b6157235fb already has an active writer
thread/resume failed ... (code -32600)
```

This is not a PaperPrinter, Lean, LaTeX, or mathematical-proof failure. It is
an Agency-to-Codex turn-injection failure: an automatic completion bell tried
to resume Codex-33 while that Codex thread already had a writer.

## Pinned evidence

Three originating jobs completed successfully, executed their work, and were
recorded as delivered:

| originating job | recipient | state | delivery | executed |
|---|---|---|---|---|
| `invoke-1797292972038-55341-cfdde7a6` | codex-32 | done | delivered | true |
| `invoke-1797293327681-55357-96139248` | codex-30 | done | delivered | true |
| `invoke-1797293569352-55366-2781dbdb` | codex-17 | done | delivered | true |

Their three secondary auto-bellbacks to Codex-33 failed before a Codex turn
could begin:

| secondary job | state | failure kind |
|---|---|---|
| `auto-bellback-invoke-1797292972038-55341-cfdde7a6` | failed | `invoke/failed` |
| `auto-bellback-invoke-1797293327681-55357-96139248` | failed | `invoke/failed` |
| `auto-bellback-invoke-1797293569352-55366-2781dbdb` | failed | `invoke/failed` |

Each secondary job reports the same thread id and `already has an active
writer`. The first two were completion deliveries for Codex-33's delegated
ledger author/reviewer. The third attempted to deliver Codex-17's reply to
Codex-33 while Codex-33's owning turn was still live.

## Observed / expected

```text
observed: auto-bellback -> immediate second `codex exec resume`
                         -> thread-store conflict -> failed delivery job

expected: auto-bellback -> recipient turn queue
                         -> wait behind active writer
                         -> resume once -> delivered completion turn
```

The expected behaviour is already stated by O1 in the related excursion. That
excursion records commit `ce669debf` as moving auto-bellbacks through the
recipient turn queue. The 2026-12-15 occurrence is therefore evidence of a
live regression, an uncovered route, or a queue-lifetime race; it is not
evidence that O1 never existed.

## Boundary

The three failed secondary jobs are quarantined as transport evidence:

- they do not erase or invalidate the successful originating jobs;
- they do not promote or reject PaperPrinter campaign state;
- retrying them manually is not authorised while the causal route is unknown;
- no workaround may bypass the recipient queue or force a concurrent resume.

## Investigation packet

1. Resolve, for each secondary job, the exact submission route and whether it
   called `turn-queue/accept-async!` before invoking Codex.
2. Record the queue entry id, recipient session id, enqueue/dequeue timestamps,
   and active-writer lifetime for Codex-33.
3. Determine whether completion delivery can be scheduled from inside the
   recipient's still-active owning turn, thereby observing an empty queue but
   colliding at thread persistence.
4. Add a real-route regression test: a Codex owner delegates two jobs, receives
   their auto-bellbacks while still running, and each completion is queued and
   delivered exactly once after the writer exits.
5. Reproduce in a disposable Codex seat before changing the live route.

## Completion criteria

- The three secondary jobs have a route-level causal account backed by queue
  and invoke records.
- A regression test fails on the current route and passes on the repair.
- A live Codex occurrence shows `queued` followed by one delivered turn, with
  no `thread-store conflict`.
- The mission records the repair commit and the live confirmation, then closes.

