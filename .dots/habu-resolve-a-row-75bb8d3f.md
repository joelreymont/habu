---
title: "Resolve a row cell's type once across its checks"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T01:41:02.240886+01:00"
---

Problem: within one unify step on the Zen load (master 77dfc587, record /tmp/jb-upass/s2.txt.zst, tables s1.all and s2.all), 5.91M of T-RES's calls repeat an argument with no bind between; the largest repeat sites are LOGHID-AT? (912k and 892k), MOVE-VAR-FACING (584k), FIELD-PARAM? (537k) and LOAN-FIELD? (517k) in src/core/checker.f, U-ROW's per-cell checks, plus RAW-BLOCK? re-resolving a term U-BIND holds (116k) and U-TAKES its pair (14k). Acceptance: each cell pair's types are resolved once per check sequence and passed; the 9351 programs identical; the Zen load's instructions lower. Depends: none.
