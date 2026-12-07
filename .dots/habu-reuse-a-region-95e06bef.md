---
title: "Reuse a region's large freed blocks"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:58:35.087016+01:00"
blocks:
  - habu-keep-a-250-84e45ced
---

Problem: a region (src/lib/sparql/region.f) may give a 4 KB chunk a whole 53 KB spare for good, and a grown vector's old block stays held until the region ends, so a compile of many levels holds far more than it uses. Acceptance: a spare is split or matched by size and a grown vector's old block is reused in its region; statements unchanged; no heavy family's peak in emit-test.f rises. Depends: 84e45ced.
