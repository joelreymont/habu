---
title: Give one meaning to a wait past the cell
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:35:24.604695+01:00"
---

Problem: a wait window whose deadline no cell holds means no end in TASK (src/lib/task.f SLEEP-DEADLINE-AT) and AIO (src/lib/aio.f DEADLINE), but PROCESS:DEADLINE-AT (src/lib/process.f:339-345) rejects every such window but WAIT-FOREVER with E-PROC-TIMEOUT (process-test.f:716, :761). Acceptance: every wait of src/lib that takes a window gives such a window the same meaning, no end, with its tests. Depends: habu-take-wait-forever-835731ee. Claim: unassigned.
