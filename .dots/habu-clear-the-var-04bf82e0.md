---
title: Clear the variable tables in one fill each
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T00:19:21.469337+01:00"
---

Problem: TV-CLEAR-FROM (src/core/checker.f:9535) clears one cell per call across 12 tables, 2.7% inclusive on tenderd, from NEW (:9635) mostly via FACTS-REND (render.f:1191) from CHECK-FACTS (check-hook.f:181): 268,584 clears over 3.29M variable ids. Measured on Zen, tender and tenderd loads, master 251f97cc (/tmp/jb-real2/out). Acceptance: each table cleared by one fill of its range; the three loads' instructions fall by about that share; every verdict and message unchanged on the 9351 checker programs; the nine checker suites pass. Depends: none.
