---
title: TLSF finds sizes bit by bit
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T07:20:42.600109+01:00"
---

Problem: src/lib/heap/tlsf.f LOG2 and LOWEST (:61-64) loop bit by bit and fill is cell by cell; TLSF churn costs 130-460 ns per operation against libc's 63-134 ns on spark. Acceptance: LOG2 and LOWEST use the target's count-leading/trailing-zeros instruction (or one primitive) and block fill is not per cell; churn within 1.5x of libc. Depends: none.
