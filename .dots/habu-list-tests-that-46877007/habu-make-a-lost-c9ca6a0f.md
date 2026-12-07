---
title: Make a lost wake hang, not pass late, in tests
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:42:13.460851+01:00"
---

Problem: in test/proc-capture-signal.f and test/process-pty-io-smoke.f a wait renewed by each signal ends anyway once the profiler's sample limit stops the signals (about 17 min), and model-test's RESTS-CANCELLED and STOP-REST pass after their 900 s rest when a wake is lost; a regression passes late instead of hanging where the runner names it. Acceptance: in each case a regression never ends the case: the signals last until the wait ends, and nothing but the wake ends the rest. Depends: none. Claim: unassigned.
