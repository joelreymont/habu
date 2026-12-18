---
title: Subtract floats on arm64 without copying the left operand first
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T19:30:58.586088+01:00"
---

Problem: arm64 tier 0 emits a float op as a copy and a two-operand op (fmov d17, d16; fsub d17, d17, d18) where fsub d17, d16, d18 does it in one; it shows where a replay borrows a local's HELD cell (ORIENT-ADAPT after its replay-borrowing fix, change tsroyyqvokry) and in lazy-frame words. Acceptance: the cause in src/habu/t0-arm64.f's float op emission named; float ops whose source stays live use the three-operand form; a code-dump-arm64 check failing on master; the 9351 programs identical; the Zen load's instructions not higher. Depends: none. Claim: unassigned.
