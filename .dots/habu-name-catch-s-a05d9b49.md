---
title: "Name catch's caller in the instructions after its body returns"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T21:50:48.627838+01:00"
---

Problem: on arm64, catch keeps no frame record of its own; for the 3 instructions after its body returns (until it reloads x30 from the stack, src/habu/habu1.f catch), x30 still points into catch, so a sample there names catch<-(the caller of catch's caller), skipping catch's caller. Acceptance: a probe landing at least 50 samples in those instructions names catch<-(its real caller) every time; x86-64 checked for the same window; the five fault/profiler suites pass on both machines. Depends: habu-name-the-right-756a22db (the same walks learn pc-placed rules there first).
