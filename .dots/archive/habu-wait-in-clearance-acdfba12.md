---
title: "Wait in clearance's tests only as long as each case needs"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T06:25:26.605441+01:00"
closed-at: "2026-12-24T06:40:41.259083+01:00"
---

Problem: clearance-test.f takes 67 s; 51 s is waiting: HELD and QUIET wait HELD-MS (10 s, :99) though their limit is reached within a second (HELD-MS's comment covers only STANDS and FELL), and LATE sleeps 11 s (/tmp/jerry-bugs/measure-slow.md, 2026-12-24). Acceptance: each held case's limit is sized to what its own case must pass before the limit, stated beside it; the entry's time measured before and after. Depends: none. Claim: unassigned.
