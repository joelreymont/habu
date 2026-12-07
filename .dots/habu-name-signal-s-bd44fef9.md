---
title: "Name SIGNAL's stop and continue where they are spelled again"
status: open
priority: 3
issue-type: task
created-at: "2026-11-10T22:51:48.143457+02:00"
---

Problem: two files spell a signal number that src/lib/signal.f names, and neither names the word. src/lib/process-tree.f:89 has its own SIGSTOP, because signal.f requires process.f, which loads process-tree.f through process-reaper.f; its comment does not say it is SIGNAL:SIGSTOP's number, as src/lib/process.f:512 does for SIGTERM. src/lib/process-tree-test.f:35 has `19 constant SIGCONT-MACOS`, used at :78, where SIGNAL:SIGCONT (signal.f:72) can be read.

Acceptance: process-tree.f's comment names SIGNAL:SIGSTOP and why the file cannot read it; process-tree-test.f requires signal.f, uses SIGNAL:SIGCONT and holds no number of its own, and passes.

Depends: none. Claim: unassigned.
