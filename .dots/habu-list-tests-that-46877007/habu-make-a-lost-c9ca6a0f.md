---
title: Make a lost wake hang in the signal tests
status: closed
priority: 2
issue-type: task
created-at: "2026-12-07T14:42:13.460851+01:00"
closed-at: "2026-12-07T14:47:35.501001+01:00"
---

Problem: in test/proc-capture-signal.f and test/process-pty-io-smoke.f a wait renewed by each signal ends anyway once the profiler's sample limit stops the signals (about 17 min), so a regression passes late instead of hanging where the runner names it. Acceptance: the signals last until the wait under test ends, so a renewing wait never ends the case. Depends: none. Claim: unassigned.
