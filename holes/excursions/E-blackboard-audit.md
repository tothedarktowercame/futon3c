# Excursion: E-blackboard-audit — is the Agency blackboard worth maintaining?

**Date:** 2027-01-01
**Status:** IDENTIFY (proposed investigation; nothing decided, nothing removed)
**Repo:** futon3c — `src/futon3c/blackboard.clj` (1,636 lines), `emacs/futon3c-blackboard.el` (460 lines); 26 source files mention the blackboard.
**Raised by:** Joe, 2027-01-01: "I'm not even sure the blackboard feature is something that I consciously 'use' in any way in regular use ... We can think about whether or not it's worth maintaining later."
**Written by:** claude-67, at Joe's request, from what was measured that night.

## HEAD (one line)

The blackboard pushes panels (`*agents*`, `*invoke: <agent>*`, `*processes*` and others) into an Emacs through `emacsclient --eval`. Find out who reads each panel, what each costs, and which to keep, move or retire.

## What was observed on 2027-01-01

- The Agency log showed about 400 lines a minute of `[bb] async emacsclient failed: ... Argument list too long`. The `*processes*` panel had grown past the system's limit for one command-line argument (Giraffe's re-read requests alone were over 256,000 bytes), and it was rebuilt on every process update, including a touch every 500 ms per running job. So that panel had been failing for an unknown time with nobody noticing.
- Repaired that night in `c00083fb3` (large content through a temporary file, at least 500 ms between writes per buffer, unchanged content not written, failures logged once a minute). Failures went from about 400 a minute to 0.
- Earlier the same night a profile of Joe's desk Emacs charged most of its allocation to the tidy-up after `emacsclient` calls; the real cause turned out to be elsewhere (a region scan run during redisplay), but each blackboard write does make Emacs parse the whole text and redisplay.
- At the time of the repair the blackboard's socket setting pointed at `tt-agent-test`, the phone mirror's test daemon, not at Joe's desk Emacs (`server`). Some calls name `server` explicitly. Which panels reach which Emacs is not written down anywhere found.

## Questions the investigation should answer

1. **Inventory.** Every panel the blackboard writes: its buffer name, what triggers a write, how often, its size today, and which Emacs socket it goes to.
2. **Readers.** For each panel, does anything read it: Joe (by his own account and by whether the buffer is ever displayed in a window; Emacs can be asked read-only), the phone mirror, voxterm, any agent or script, any test? A panel with no reader is a candidate to retire.
3. **Duplicates.** Which panels show what another surface already shows (the `*agents*` roster against `GET /api/alpha/agents` and the voxterm page; `*invoke: X*` against the agent's own REPL buffer; `*processes*` against CYDER's own view)?
4. **Cost.** CPU in the Agency JVM and in the receiving Emacs per panel per minute, measured for a quiet ten minutes and for ten minutes with several agents working.
5. **Failure visibility.** The overflow went unnoticed because the log does not name the buffer and nothing surfaces a failing panel. What would have shown it on the first day?
6. **Design.** If a panel is kept: should Emacs pull it (a timer in the Emacs that wants it, reading an HTTP route) instead of the server pushing whole texts through `emacsclient`? Joe ruled on 2026-10-16 that served pages cache in the JVM and are not polled; say how that applies here.

## What it should produce

A table with one row per panel (keep, move to pull, or retire, with the reader and the cost that justify it), the list of code that retiring each would remove, and the smallest ordered set of packets to get there. No panel is removed by the investigation itself.

## Not in scope

The turn-stepper, the 象/馬/驴 readers and the voxterm page are separate surfaces; they are mentioned only where a blackboard panel duplicates them.

## Pointers

- Repair and its report: `c00083fb3`; `~/storage/codex-23/BB-ARGMAX-1/REPORT.md`.
- The night's Emacs profiles and notes: `~/storage/c67/emacs-heap-2027-01-01/FINDING.md`; `~/storage/c71/emacs-profile-2027-01-01/`.
