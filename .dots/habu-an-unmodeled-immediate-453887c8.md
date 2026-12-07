---
title: "Place an unmodeled immediate in a does> clause in the load"
status: open
priority: 3
issue-type: task
created-at: "2026-11-10T15:25:57.186812+02:00"
---

Problem: the load rejects the wrong token when a `does>` clause uses an immediate word whose effect is not `( -- )`. With `: RAW-IMM ( -- n ) 5 ; immediate` on line 1, `: MK ( -- ) create 0 , does> ( -- ^n ) RAW-IMM ;` is E-UNDEFINED at `does>` (2:24), "`does>` is a keyword, not a word". The check gives the right record: E-UNMODELED-IMMEDIATE at `RAW-IMM` (2:40, bytes 72 to 79). In a plain body the load is right too. Cause: before an immediate runs, the load checks the text so far, head and clause, as one body (src/core/check-hook.f:117 calls CHECK-TARGET!, src/core/check-walk.f:2266). Only the native compiler's split sets DOES-SPLIT (check-walk.f:2727), so this walk takes `does>` for an ordinary word.

Acceptance: the load gives the check's record at its place; an undefined word in the head is still rejected first, at that word; test/diag-position-test.f holds both in the load and the check.

Depends: none. Claim: unassigned.
