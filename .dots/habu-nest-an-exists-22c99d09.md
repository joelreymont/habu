---
title: "Nest an EXISTS's parts only its FILTERs link"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T05:27:27.607418+01:00"
---

Problem: an EXISTS or NOT EXISTS body joins parts that share no variable it binds, linked only by a FILTER, as one FROM list, and PostgreSQL estimates their product and plans the body for its first row, so near-tied join orders decide the time: RV2-u-f107-185's NOT EXISTS body, t18 (20,002) x t19 (200) x the rest, is estimated at 4,000,400 rows and returns 0; a 1/9 change to one estimate flips master's plan, and the union-columns change (habu-write-a-union-fc3ff234) flips it on grown, 68 to 322 ms. Hand forms (/tmp/carl-unj4): the parts the outer row does not reach, with the FILTERs reading them, as one nested EXISTS (SELECT 1 FROM parts WHERE filters) estimate 1 row and flip under neither perturbation. Acceptance: such parts are tested in a nested EXISTS with their FILTERs; RV2-u-f107-185 on master and with the union-columns change answers as master within master's plain and grown times, under both perturbations; answers unchanged; no corpus statement reads more rows or runs slower. Depends: none. Claim: unassigned.
