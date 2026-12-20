---
title: "Make the docs' ../src require agree with how a dependency's root resolves"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T23:30:39.532147+01:00"
---

Problem: docs/forth.md ~:296-299 tells an entry below its tree to require ../src/model.f, but a dependency keeps the root that resolved it, so model.f's own tree-relative requires (src/...) are looked up under the entry's directory, the Habu tree and the working directory, and fail E-MISSING-SOURCE unless hb runs from the tree's root (Maki lane rootfind, 2026-12-20). Reproducer: /tmp/tim-van/rootfind-habu (README, exp/: e.f fails rc 70, e2.f with SOURCE-ROOT:ROOT! passes). SOURCE-ROOT:ACTIVE-SOURCE (src/core/include.f:2551) is public but undocumented. Also (Maki lane rootfind, 2026-12-20): the other documented way, a top-level SOURCE-ROOT:ROOT!, ends tools/check.f's check of that file and every file that loads it (forth-card.md :424-431, W-CHECK-STOPPED), so an entry below its tree can have either working requires or a static check, not both. Acceptance: the docs' advice for an entry below its tree works from any working directory (ROOT!, or a dependency reached through ../ taking its own tree as its root), with a test of e.f's form, and check.f checking such an entry (it follows a top-level ROOT! with a literal operand, or the ../ rule needs no ROOT!). Depends: none. Claim: unassigned.
