---
title: "Find why a pty scope's tree kill cannot list a dir"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:47:35.687950+01:00"
---

Problem: every run of test/process-pty-io-smoke.f prints `process: process tree of a killed child not ended, code -9170` (E-FS-LIST-OPEN) from WALK-REPORT under PROCESS:KILL-TREE (src/lib/process.f:500-507) during a PTY scope's teardown, and still exits 0. Acceptance: the cause named from evidence and fixed there: a tree kill of a child that has already ended reports nothing, and a real failure to end a tree fails the case that made it. Depends: none. Claim: unassigned.
