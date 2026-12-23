---
title: Breakpoints and profiling in a Windows engine
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:57.182598+01:00"
---

Problem: the Windows x86-64 seam's PROFILER, (src/os/windows-x86-64/rows.f:1907) and PRIMS-COMPLETE (:1910) are empty and its BP-HANDLER, (boot.f:645) and SAMPLE-ENTRY, (:671) only 2drop, so a Windows engine has no breakpoint or profiler entry and its kernel is never checked complete (arch census, 2026-12-23). Acceptance: a Windows engine stops at a breakpoint and samples under the profiler as Linux does, and its kernel's primitive set is checked; proved on the Windows host. Depends: habu-run-the-windows-e9629b5f. Claim: unassigned.
