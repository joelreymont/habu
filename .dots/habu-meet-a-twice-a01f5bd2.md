---
title: "Meet a twice-left inner quotation's literal facts per cell"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T06:18:36.908942+01:00"
---

Problem: after 'Meet a quotation's literal facts at a join', a quotation that leaves the same inner quotation twice (e.g. `[: [: 400 ;] dup ;]`) joined with a path whose two inner quotations hold different literals shares one copy between both cells, so that copy takes the intersection of both partners' facts and the verdict can still depend on branch order. Acceptance: such a join keeps each cell's literal fact as two separate quotations would, in either branch order; a test in test/diag-position-test.f for both orders; the 9351 checker programs keep every verdict. Depends: none.
