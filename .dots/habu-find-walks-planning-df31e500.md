---
title: "Count a walk's planning as the stack writes it"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T16:19:41.842662+01:00"
---

Problem: with the planner stack, 400 own rows walks is rejected from k=24 (master accepts 50): the stack counts about 65 MB at 24 (its pattern's parts about 53 MB) where its own statement, every walk's WITH at the head, plans in 52,912 KB, and 60,390 KB at 50. Master's statement, each walk's WITH nested in the next walk's FROM, plans in 248,658 KB at 24, as PostgreSQL copies the inner query per level (subselect.c:972, allpaths.c:2565); the stack's count may still charge those copies. Acceptance: the count over walks is never below and close to what the stack's statement plans in, so walks compile up to master's 50 and plan within 64 MB, measured with KB-ON. Depends: habu-keep-a-store-917cd7ef.
