---
title: Compare symbol packages by entry number
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T19:58:19.540299+01:00"
---

Problem: src/core/checker.f SYM-MATCH? compares each candidate's package string, though a symbol's package is now an entry of the package table (SYM.PKG). Acceptance: SYM-MATCH? compares package entry numbers; the Zen load (/tmp/jerry-hbmem/m3/zen-m.f) gives the same output with fewer string compares. Depends: none. Claim: unassigned.
