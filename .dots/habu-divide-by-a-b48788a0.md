---
title: Divide by a literal with a reciprocal on arm64
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T22:13:28.603432+01:00"
---

Problem: tier 0's arm64 DIV-LIT (src/habu/t0-arm64.f) divides by a literal with sdiv, while x86-64's (src/habu/t0-x64.f) multiplies by a reciprocal (e.g. imul by 0x2aaaaaaaaaaaaaab for 48); the record-index words divide by 48 on every bind, and sdiv costs several cycles more. Acceptance: arm64 divides by a literal with a multiply-high by the reciprocal and the shifts x86-64 uses (smulh), same results for every dividend including the most negative; compiler-divide-literal passes; the 9351 programs identical; the Zen load's cycles lower. Depends: none.
