---
title: Spawn any number of PTY children
status: closed
priority: 2
issue-type: task
created-at: "2026-12-04T14:50:04.562969+01:00"
closed-at: "2026-12-04T18:54:30.038313+01:00"
---

Problem: src/lib/process-pty-handle.f keeps 16 PTY children (E-PROC-PTY-CAPACITY). Acceptance: one record per child with an outer field replacing IO-OUTER; E-PROC-PTY-CAPACITY deleted; a test runs 40 PTY children at once; PtyTarget passes TLC. Depends: none. Claim: unassigned.
