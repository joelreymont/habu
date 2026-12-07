---
title: "Let a loop sum what it reads from a caught value"
status: open
priority: 2
issue-type: task
created-at: "2026-11-11T13:29:30.050833+02:00"
---

Problem: a loop that adds up numbers read from a caught value is rejected: `variable TICK  8 BUFFER: B  : STEPB ( ^u8 -- ^u8 ) {: q :} TICK @ 0= if 9 throw then q ;  : M ( -- n ) B [: STEPB ;] catch {: v c:n :} c 0<> if c throw then 2 3 0 ?do v c@ + loop ;` is E-LOOP-CARRIED at `loop`. The same loop in a word that takes `v` loads. As read, not traced: the sum inherits the caught value's lost lineage, the entry literal 2 has none, and ROW-META= (src/core/checker.f:6038) and GROUP-META= (:6031) demand that entry and edge agree. docs/forth.md:2995 says a word drops a cell's proof; no doc says a number keeps it. To settle: whether any loop that replaces a carried cell with one of another lineage could later read a stale value; if none can, the rule is too strict for all of them. Acceptance: the program loads and is a test in test/catch-stale-suite.f, or docs/forth.md and the card state the rule with the stale read it prevents; a loop that could carry a stale cell stays rejected, with a test. Depends: none. Claim: unassigned.
