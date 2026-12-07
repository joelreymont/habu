---
title: Assert state, not wall time, in argv and tree tests
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:42:13.425218+01:00"
---

Problem: /tmp/jerry-kai/walltime-census2.md lists 18 captures in src/lib/process-argv-test.f that pass a 1000-5000 ms deadline and expect the child to finish first, and src/lib/process-tree-test.f:318 RESUME-WALK-IN asserting no KILL-TREE walk was cut off after src/lib/process-tree.f:70 SETTLE-MS; a loaded host fails them without a defect. Acceptance: no assertion in either file fails because elapsed wall time passed a bound; each file passes while stopped for seconds mid-case. Depends: none. Claim: unassigned.
