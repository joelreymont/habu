---
title: "Add the profiler's per-machine pieces"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-29T05:45:56.558965+01:00"
closed-at: "2026-11-29T07:59:54.510129+01:00"
---

Problem: the one-profiler design (parent) needs, per machine and by hand, a SIGALRM entry that calls SAMPLE through SAMPLE-CELL and LIMIT through LIMIT-CELL, six private primitives (thread-self, thread-handle, thread-signal, thread-release, sample-signal, and timer-arm, a one-shot ITIMER_REAL so the sampler re-arms after each sample), and on x86-64 a context-free monotonic-ns read. Acceptance: all exist on arm64 and x86-64, unreached by the current profiler, and both engines build cold and warm to the same bytes. Depends: none. Claim: unassigned.
