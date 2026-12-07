---
title: Open a compile region by one word
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T01:12:25.019475+01:00"
---

Problem: 14 sites in src/lib/sparql (emit-arms.f:493, emit-union.f:513/813/1001, emit-item.f:186/344/363, emit-fold.f:600/1182/1315/1333, emit-branch-aggregate.f:216/1100) write 'plan TREE SYNTAX-ARENA @ ARENA:ALLOCATOR plan PLAN-SPARE NEW-REGION' inline, four of them inside 'PLAN-REGION @ NULL-PTR = if ... else SUB-REGION then', and the same word is defined twice as OWN-REGION (emit-walk.f:1073) and SPARE-REGION (emit-branch-aggregate.f:315). Acceptance: one word makes a top-level region and one a region nested in PLAN-REGION, every site calls them, SQL unchanged. Depends: none. Claim: unassigned.
