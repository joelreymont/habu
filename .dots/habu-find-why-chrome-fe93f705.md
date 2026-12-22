---
title: Find why Chrome crashed in clearance REVIVED under a parallel run
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T08:54:41.464023+01:00"
---

Problem: one parallel test run (lane jb-finally-a, 35 suites in parallel on spark) failed clearance REVIVED: Chrome sent Inspector.targetCrashed for the whole page and the case got code 2 with 0 clicks; it passed on the rerun and in the final run. Unexplained, so a defect until its cause is known (Quality: a flaky run is a failure). Acceptance: the cause found and fixed at it (Chrome's renderer under memory or process limits, the test's own timing, or the clearance code), with a reproducer. Depends: none. Claim: unassigned.
