---
title: "Find why with-tick's capture missed a tick under load"
status: active
priority: 2
issue-type: task
created-at: "2026-12-15T20:24:10.400169+01:00"
---

Problem: stdlib-process-fixtures failed once on spark under load 34-48, 'with-tick: a capture calls the tick, a period apart' (src/lib/process-test.f, PROCESS:WITH-TICK), stderr 'the look at a child past its deadline threw, code -9967', and passed on rerun unchanged. Acceptance: the cause is found and fixed at its root (the library or the test), shown by a reproducer that fails before and passes after. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/with-tick.
