---
title: "Write a spread value's parts once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T00:47:09.385506+01:00"
---

Problem: an IF whose arms have two native roots gets a spread value (SELECT-SPREAD, src/lib/sparql/emit-expression.f:1700) whose every part is a CASE repeating the IF's whole test (+IF-ROOT :1662), and a reader that writes several parts writes the test again for each: STR-SPREAD+ (:522) writes each part twice, as +SPREAD-KEY (src/lib/sparql/emit-aggregate.f:309) does. On emit-test's IN-STORE, FILTER(CONTAINS(STR(Ed), "a")) with E0 ?w and Ed IF(CONTAINS(STR(E(d-1)), "x"), ?w, 0) over urn:word writes 1,065 bytes of SQL at depth 1, 48,861 at depth 4 and 12,430,301 at depth 8, four times per level. Acceptance: that nest's SQL grows linearly with depth with the same answers, and depth 16 compiles within HEAVY-MAP, pinned in emit-test; every reader that makes one value of a spread (its term, STR, BOUND and an ORDER BY key) writes an IF's test once. Depends: none. Claim: unassigned.
