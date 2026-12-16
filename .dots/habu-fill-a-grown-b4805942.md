---
title: "Fill a grown store's tail without touching its pages"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T20:34:53.971455+01:00"
---

Problem: VRI-AK-GROW (src/core/checker.f near :12721), render.f SEEN-GROW (near :107) and ROWMAP-SLOT (near :10284) write UNBOUND across a grown store's whole new tail, touching every new page, the cost 1eb15bc126b6 removed from the TV planes; ARENA-CELLS-UNBOUND is 0.10% of the Zen load (master d668a98a). Acceptance: a grown tail is read as unbound without being written first; the 9351 programs identical; the Zen load's instructions and peak RSS no higher. Depends: none.
