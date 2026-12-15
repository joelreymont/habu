---
title: "Keep RV2-u-f103-25's time in step with its base"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T15:55:31.913293+01:00"
blocks:
  - habu-look-a-group-845f8e4d
---

Problem: corpus statement RV2-u-f103-25 takes 1,153 ms and reads 40,839 rows on zen-test's carl_wsjj_plain but passes the 20 s statement_timeout on carl_wsjj_grown (the plain data ten times over), on master 5e82aca4: at least 17 times the time for ten times the data. Its MINUS is a NOT EXISTS run once per left row (1,581 plain, 15,810 grown), and each run reads the MINUS group's OPTIONAL, written as arms over materialized CTEs, whole: the case habu-look-a-group-845f8e4d describes. The smallest statement that grows so is SELECT * WHERE { ?v17 <urn:a> ?v16 MINUS { ?v16 <urn:a> ?v28 . { ?v30 <urn:a> ?v28 OPTIONAL { ?v30 <urn:b> ?v31 } } } } (1,320 ms plain, a timeout grown). Acceptance: on carl_wsjj_grown it answers master's answer within ten times its plain time; no corpus statement reads more rows or runs slower. Depends: habu-look-a-group-845f8e4d.
