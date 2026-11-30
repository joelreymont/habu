---
title: Reject a pointer that outlives its region
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T12:03:41.479551+01:00"
---

Problem: twice a SPARQL compiler record made in memory a region frees early was kept by a longer-lived record (a walk's CTE list in an EXISTS region; a VALUES item's verdicts made in a nested group's frame); tests catch it only for the exact combination, and a zeroed read can give wrong SQL silently. Raw pointers carry no lifetime (docs/design.md Ownership). Acceptance: the checker rejects such a store before the program runs, shown on both defects. Depends: a design.
