---
title: "Zero block-heap blocks at the fill primitive's speed"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-30T05:58:23.562897+01:00"
closed-at: "2026-12-30T06:14:58.723066+01:00"
---

Problem: ARENA-ZERO (src/core/arena-pages.f:36-45) zeroes one cell per loop turn; called by TAKE (src/core/block-heap.f:591) and REFIT (:618) it is 66-75% of BLOCK-HEAP's cycles in the hunt's probes, and the checker calls it too (src/core/checker.f, 7 sites); the fill-bytes primitive behind SPAN:FILL zeroes 8 B per instruction. Acceptance: ARENA-ZERO runs at the fill primitive's speed; the probes' and the engine build's instructions:u drop. Depends: none. Claim: unassigned.
