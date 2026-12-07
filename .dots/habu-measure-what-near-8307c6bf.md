---
title: Measure what near-limit compiles hold
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T02:35:10.162634+01:00"
---

Problem: 15 heavy families peak between 786,432 and 983,040 bytes of emit-test.f's 1 MiB and the reproducer of habu-compile-a-long-af159487 at 1,343,488; except opt-nested, nobody measured which words allocate their live bytes, and about 20% of mapped bytes are not live with no measured cause. Acceptance: for each such family and the reproducer at its peak, live bytes by allocating word and mapped-but-not-live bytes by kind (work-arena chunk kept after a cut, alone-block rounding, chunk tails, idle region spares, a grown vector's old blocks), measured through the allocators. Depends: none. Claim: unassigned.
