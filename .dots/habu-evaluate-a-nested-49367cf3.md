---
title: Evaluate a nested EXISTS chain once per level, not per outer row
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T16:44:48.605482+01:00"
---

Problem: a chain of n correlated EXISTS or NOT EXISTS levels that PostgreSQL cannot pull up (an OR with a constant, an OPTIONAL or a UNION in the body) runs each level per row of the level above, so reads grow with the fan-out to the power n. On zen-test's carl_wsjj_plain (about 6,000 triples), at master 5e82aca4: corpus NGT-2 reads 116,245 rows, NGT-4 758,224, NGT-6 4,449,940, NGT-8 25,631,361 (16.7 s); OF-2 31,930, OF-4 316,630, OF-6 2,780,875, OF-8 4,841,564. Reads scale ten times on carl_wsjj_grown, so NGT-6, NGT-8, OF-6 and OF-8 pass the 20 s statement timeout there. Acceptance: on carl_wsjj_plain, NGT-n and OF-n for n = 2, 4, 6, 8 read at most n/2 times the rows of their n = 2 member with master's answers, and all four answer on carl_wsjj_grown within the timeout; no corpus statement reads more rows or runs slower. Depends: none.
