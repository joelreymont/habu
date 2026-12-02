---
title: "Prove each heavy check's 1 MiB at its worst size"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T17:47:06.033449+01:00"
closed-at: "2026-12-02T21:20:39.218768+01:00"
---

Problem: a compile's ARENA:PEAK is not monotone in query size (it moves in 64 KiB steps over bytes that dip between neighbouring sizes, and plans and rejections switch on counts), yet emit-test.f's heavy checks measure a family only at its top size (HEAVY-SHAPE) or at k, k+1, p and top (HEAVY-FAMILY). Swept at every size, 10 of 54 families peak above every checked size: const maps 983,040 at its rejected sizes 449-510 against 491,520 at each checked one; 35 families are unswept. HEAVY-OWN-ROWS gives its roots one shared `in`, a store sparql.f's contract (different shapes hold disjoint terms unless one is within the other) does not describe. Acceptance: each heavy family shows its peak within 1 MiB at the size where its peak is greatest up to 16,384 characters, on descriptions the contract describes. Depends: none.
