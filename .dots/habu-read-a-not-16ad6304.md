---
title: Read a NOT EXISTS nest in rows linear in depth
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T18:38:47.582198+01:00"
---

Problem: nested NOT EXISTS levels read rows that multiply with depth while their EXISTS twins grow linearly. On zen-test's carl_wsjj_plain, master reads for test/sparql/corpus/NU-K (each level a NOT EXISTS of a union reading the level above's variable) 11,998, 57,987, 72,670, 325,793, 1,791,003 and 10,094,417 rows at K = 1, 2, 3, 4, 6, 8, and for PN-K (a sibling triple and a union, the next level in a FILTER's ||) 17,997, 256,969, 271,068 and 3,538,015 at K = 1-4, timing out at 8; U-K and PS-K, the same with EXISTS, add 6,000 and 16,000 rows a level. NU-6, NU-8 and PN-4 pass the 20 s timeout on carl_wsjj_grown. Acceptance: NU-K and PN-K read rows growing at most linearly in K to K = 8 on carl_wsjj_plain and carl_wsjj_grown, with answers equal to master's; no corpus statement slower; a test fails on today's SQL. Depends: none. Claim: unassigned.
