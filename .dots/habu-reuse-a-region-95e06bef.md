---
title: "Reuse a region's large freed blocks"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:58:35.087016+01:00"
---

Problem: a region (src/lib/sparql/region.f) may give a 4 KB chunk a whole 53 KB spare for good, and a grown vector's old block stays held until the region ends, so a compile of many levels holds far more than it uses. Acceptance: a spare is split or matched by size and a grown vector's old block is reused in its region; statements unchanged; no heavy family's peak in emit-test.f rises, and the rises a region's side bytes brought, where a spare more than twice a request sits idle while the lasting allocator takes from the arena (TAKE-FIT, REUSE-ALLOC), fall back: exists 169, 170 and 254, last branch 63, 151 and 152, opt-nested-bind 80 and 81, opt-nested-sum 4164. Depends: none.
