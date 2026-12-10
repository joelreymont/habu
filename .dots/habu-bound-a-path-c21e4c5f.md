---
title: Bound a path nest whose innermost test fails
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T14:05:15.408044+01:00"
---

Problem: a nest of FILTER EXISTS levels each walking a property path runs each level's test again for every route that reaches the same key, so when the innermost test fails the rows read grow three times a level on every form tried (1,211,647 rows at depth 5 on 5,999 rows; /home/joel/carl-briefs/zen-load/pathnest-report.txt, c2rz and cw from one subject). Acceptance: each level tests a key once, the rows read linear in depth at depth 8 on that data; answers as master's where master finishes. Depends: habu-run-a-nest-63b67192.
