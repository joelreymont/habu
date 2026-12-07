---
title: "End a capture on the child's exit (timer lane 1)"
status: open
priority: 2
issue-type: task
created-at: "2026-11-10T22:34:19.434107+02:00"
---

Problem: a capture (src/lib/process.f, POLL-CAPTURE and DRAIN-READY) ends when both output pipes reach end of file. When the child has exited but something it started still holds a pipe, the capture waits until its deadline, or for ever under WAIT-FOREVER. The unlanded commit 789de1df "End a capture on the child's exit" is an earlier form of the fix, in conflict with master.

Acceptance: a capture ends on its child's exit, once what the child wrote is read; only when a pipe is still held after the exit is the child's tree killed. A case in test/capture-tree-test.f holds it and hangs on master.

Depends: none. Claim: unassigned.
