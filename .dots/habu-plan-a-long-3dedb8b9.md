---
title: Plan a long IN list without a copy per member
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T15:01:08.486850+01:00"
---

Problem: a long IN or NOT IN list is copied wherever PostgreSQL copies its condition. A typed IN of 8,166 members plans in 25,433 KB, 3.11 KB a member, half of it copies per wrapping subquery level; a NOT IN of 1,452 members (emit-test's nodes family) is pushed into each arm of the node union and plans in 351,991 KB, 0.22 KB per member per arm. Acceptance: the list written so its planning does not grow with members times copies, a selective list still reaching each arm's index, rows equal, measured with KB-ON at both families' largest accepted sizes. Depends: none.
