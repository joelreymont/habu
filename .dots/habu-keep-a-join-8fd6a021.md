---
title: "Keep a join of two ticks' throw masks"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:15:55.508543+01:00"
---

Problem: a join of two ticked words keeps only the first tick's throw masks (case j1 of the throw-by-value lane, /tmp/jerry-kai/throwswap-report.md 'Out of scope'), accepted on master too, so a throw path the second tick takes is unchecked. Acceptance: the j1 program is rejected; a join of two ticks with equal masks loads. Depends: none. Claim: unassigned.
