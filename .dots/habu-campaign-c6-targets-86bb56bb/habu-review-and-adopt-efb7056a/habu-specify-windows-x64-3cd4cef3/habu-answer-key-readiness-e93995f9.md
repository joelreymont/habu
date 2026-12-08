---
title: Answer key readiness on a Windows console as Linux does
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T21:02:00.627723+01:00"
closed-at: "2026-12-08T10:02:41.060173+01:00"
close-reason: "stale: no longer applies"
blocks:
  - habu-load-genio-core-3c672a5f
---

Problem: genio-core.f's Windows TERMINAL-READY? waits on the console handle, which any input record signals (focus, mouse, key-up), so it answers true and KEY then waits; a NUL or file stdin answers ready where Linux's FIONREAD answers false. Acceptance: TERMINAL-READY? is true on a console only with a key-down record waiting, and on a pipe, NUL or file only with bytes waiting, as on Linux; checked on pulsar. Depends: habu-load-genio-core-3c672a5f. Claim: unassigned.
