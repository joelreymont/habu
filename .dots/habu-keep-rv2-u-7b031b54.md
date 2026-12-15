---
title: "Keep RV2-u-f103-25's time in step with its base"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T15:55:31.913293+01:00"
---

Problem: corpus statement RV2-u-f103-25 takes 1,153 ms and reads 40,839 rows on zen-test's carl_wsjj_plain but passes the 20 s statement_timeout on carl_wsjj_grown (the plain data ten times over), on master 5e82aca4: at least 17 times the time for ten times the data. Acceptance: on carl_wsjj_grown it answers master's answer within ten times its plain time; no corpus statement reads more rows or runs slower. Depends: none.
