---
title: Reap a Windows child whose usage read fails
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T17:54:12.885111+01:00"
---

Problem: src/lib/os-process/windows.f ENDED (about :576, commit 'Tell a child's CPU time and peak memory'): when GetProcessTimes or K32GetProcessMemoryInfo fails, the reap fails with E-PROC-WAIT for a child that did exit, so its exit status is lost. Acceptance: a child that exited is reaped with its exit status whatever the usage reads answer, and a failed usage read is told apart from a failed wait; shown on Windows. Depends: Windows work resuming (shelved 2026-12-04). Claim: unassigned.
