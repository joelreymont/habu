---
title: Estimate a DISTINCT over a union of sources
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T04:45:16.678458+01:00"
---

Problem: a DISTINCT sub-SELECT over a triple read from several sources is written as GROUP BY over a UNION ALL of per-source GROUP BYs, which PostgreSQL estimates at its 200-row default whatever the sources hold (RV2-u-f107-185's t19: 200 estimated, 18,980 read on carl_wsjj_grown; RV2-u-f109-130: 200 against 2,000). Written as the per-source GROUP BYs joined by UNION with no outer GROUP BY, PostgreSQL estimates the sum of the arms' groups (t19: 31,038) and runs the same plan. Acceptance: such a DISTINCT, its arms selecting only its keys and no aggregate, is estimated within twice its rows on plain and grown where its arms do not overlap; answers unchanged; no corpus statement worse. Depends: none.
