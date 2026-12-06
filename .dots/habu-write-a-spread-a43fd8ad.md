---
title: "Write a spread value's parts once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T00:47:09.385506+01:00"
---

Problem: an IF whose arms have two native roots gets a spread value whose every part is a CASE repeating the IF's whole test, and STR-SPREAD+ (src/lib/sparql/emit-expression.f:593) writes each part twice (in WHEN v IS NOT NULL and again in STR-LEAF+), so a nest Ed = IF(STRLEN(STR(E(d-1))) = 1, ?w, 0) under FILTER(Ed = "a") over an always-bound string ?w holds four copies of the level below per level: 2,959 bytes of SQL at depth 3, 2,676,399 at depth 8, and at depth 16 a 450-byte query compiles for 71 s and stops with E-MEM-MAP asking for 175,377,842,176 bytes (found on the settled-IF stack, whose commits do not touch these words). Acceptance: that nest's SQL grows linearly with depth with the same answers, and depth 16 compiles within HEAVY-MAP, pinned in emit-test. Depends: none. Claim: unassigned.
