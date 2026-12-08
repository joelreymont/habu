---
title: "Bring back three peaks a lent region raised"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:58:35.087016+01:00"
---

Problem: at 14e2cf8e (a lent region's side bytes kept in its block) the peaks of opt-nested-bind 80 and 81 and framed union 505 in emit-test.f rose against its parent bc1a7dd7 (opt-nested-bind 80 from 458,752, 81 from 425,984, framed union 505 by 64 KiB). For 81, TAKE-FIT (src/lib/sparql/region.f) passes over a 13,312-byte spare, more than twice a region's 4,096-byte fill chunk, so the chunks come from the arena; the other two causes are not found. Acceptance: the three peaks at bc1a7dd7's or below, no other heavy family's peak rising, statements unchanged. Depends: none.
