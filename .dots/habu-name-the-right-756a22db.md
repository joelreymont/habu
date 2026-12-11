---
title: Name the right caller for a sample during a throw
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T21:35:18.650638+01:00"
---

Problem: src/habu/profiler.f (x86-64 note above RECORD-OPENS) and arm64's BTHROW-UNWIND (src/habu/habu1.f) move the frame pointer to the catcher a few instructions before the jump, so a sample there names the catcher's callers: /tmp/jb-x86l4s/probe/fault.f shows a false (LFAULTREC)<-PB-W edge in about 1 of 4 runs on x86-64. Acceptance: on both machines, 20 runs of that probe name only edges of the probe's real call graph; both profilers' walks agree. Depends: none.
