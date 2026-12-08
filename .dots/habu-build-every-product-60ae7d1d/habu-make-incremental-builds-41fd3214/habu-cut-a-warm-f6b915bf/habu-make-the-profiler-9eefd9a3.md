---
title: "Make the profiler's inclusive counts true"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-13T04:37:15.158739+02:00"
closed-at: "2026-12-08T10:02:40.797257+01:00"
close-reason: no one shown to meet it
---

Problem: tools/build-profile.f's inclusive counts are wrong both ways: src/habu/profiler.f WALK counts every stack cell that holds a code address as a frame, stale ones included (LINKER:TOP-SCOPE?, one line that returns before LINK-PART, shows 17.7% inclusive with no self samples), and off the main stack SCAN-END stops after PROF-WALK-CELLS (64) cells within the 4 KiB block (HB-BUILD-CORE:ENGINE-BODY shows 20.4% of a build that spends about 61% of its wall time in it). Acceptance: the profiler walks the real call chain, so a word's inclusive count is the samples taken while it is on the stack, checked on a build whose phases were timed. Depends: habu-profiler-a-small-14b79768 (the walk follows frames). Claim: unassigned.
