---
title: Estimate a DISTINCT over a union of sources
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T04:45:16.678458+01:00"
---

Problem: a DISTINCT sub-SELECT over a triple read from several sources is written as GROUP BY over a UNION ALL of per-source GROUP BYs, which PostgreSQL estimates at its 200-row default whatever the sources hold (RV2-u-f107-185's t19: 200 estimated, 18,980 read on carl_wsjj_grown), so the join order around it rests on near ties: dropping one unread union column (change unzmtytu) flips one and costs 10x the instructions. Acceptance: such a DISTINCT is estimated within twice its rows on plain and grown; answers unchanged; no corpus statement worse; RV2-u-f107-185 with unzmtytu within 1.10x master's instructions. Depends: none.
