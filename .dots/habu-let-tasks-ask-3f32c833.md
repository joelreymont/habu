---
title: "Let tasks ask for the engine's path at once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T17:19:24.277587+01:00"
---

Problem: ENGINE-ID:OWN-PATH and KEY$ (src/lib/engine-id.f) fill a process-wide buffer at their first call and then set a done cell with a plain store, with nothing that keeps a second thread out: a task that calls while another fills may read the buffer before its bytes, and on arm64 may see the done cell before them. PROCESS:REAPER-START calls OWN-PATH, so every program that starts reapers from tasks meets it; test/gate-pool.f calls it once in RESET to hide it. Acceptance: any thread may make the first call of either word, shown by tasks that start together, and gate-pool.f's early call is gone. Depends: the pool's task per test (dot habu-find-why-suite-730257b4). Claim: unassigned.
