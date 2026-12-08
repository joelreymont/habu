---
title: "Write an OPTIONAL's FILTER once over its branches"
status: open
priority: 3
issue-type: task
created-at: "2026-12-08T01:21:29.745442+01:00"
---

Problem: an OPTIONAL joined branch by branch copies its whole FILTER into every branch (src/lib/sparql/emit-arms.f +MET-BRANCH): a store of 165 sources and a FILTER of 8 conjuncts compile in 983,040 to 1,245,184 bytes and take 39 to 101 MB to plan, growing with sources times conjuncts. The copies let a branch fold the conjuncts its constants settle. Acceptance: the statement and its planner memory grow with the sources plus the conjuncts, a branch its constants settle is still dropped, answers unchanged and no Zen corpus query slower. Depends: none.
