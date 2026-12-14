---
title: "Instantiate a callee's effect once per call across trials"
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T20:37:34.465873+01:00"
---

Problem: E-INST-FROM (src/core/checker.f, find by name) is about 0.9% of the Zen load; 29-32% of its calls redo a node already built in the same step, from EFF-APPLY inside TRY-PRIMS trials (7.75% inclusive), which instantiate a candidate's effect again for each trial. Measured on the Zen load (/tmp/jb-real6m/out; zen.trace9). Acceptance: the repeated instantiation found with exact counts and removed at its cause (or shown necessary), with every verdict and message unchanged on the 9351 programs; the Zen load's instructions fall; the nine suites pass. Depends: none.
