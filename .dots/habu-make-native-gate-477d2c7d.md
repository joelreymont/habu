---
title: "Make native-gate-debug's profiler check not turn on chance"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T00:38:54.770665+01:00"
---

Problem: native-gate-debug fails under load (test/gate-debug-lib.f:348, 'profiler did not name a word compiled after prof-on'): on spark, all 239 samples landed in BUSY and none in the two-instruction word LEAF, so whether the check passes depends on where samples fall (seen by a Maki lane, 2026-12-17). Acceptance: the check shows the profiler names a word compiled after prof-on in every run, under load too; a rerun of the suite on a loaded spark passes it. Depends: none. Claim: unassigned.
