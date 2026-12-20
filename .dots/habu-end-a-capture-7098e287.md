---
title: "End a capture's child when its task is halted"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T18:21:13.190827+01:00"
---

Problem (CMD:REAPED review P1, 2026-12-20): a TASK:HALT during a capture leaves the child alive: TICK-RUN (src/lib/process.f:707-711) and THROW-CAPTURE end the capture through catch, which a halt passes (docs/forth.md: a halt runs only finally). A probe halted a task under a pausing WITH-TICK during an unreaped run: after JOIN the command and its sleeper were still alive. HALTED-TASK (process-command-test.f) halts only after a run. Acceptance: a halt during any capture ends its child's tree (the cleanup in finally), with a test that halts mid-capture and finds no live member after JOIN. Depends: none. Claim: unassigned.
