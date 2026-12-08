---
title: "Find walks' planning past its level count"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T16:19:41.842662+01:00"
---

Problem: with the planner stack, 400 own rows walks at k=24 (the first size it rejects; master accepts 50, m.peaks base44) plans in 248,650 KB at window 1 and 248,640 at window 8 where the level sums count about 65 MB, so the stack accepts k=23, which is likely past 64 MB as well; the window does not move it, so the memory is not the join search the level sums count. Acceptance: the cause found (what PostgreSQL builds per walk that no level counts) and fixed in the statement written or the count, so the largest accepted walks size plans within 64 MB, measured with KB-ON. Depends: habu-keep-a-store-917cd7ef.
