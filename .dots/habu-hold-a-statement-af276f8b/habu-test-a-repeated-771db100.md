---
title: Test a repeated FILTER or conjunct once
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T04:06:16.509689+01:00"
---

Problem: a query that repeats a FILTER or an && operand makes the compiler write the repeat's SQL and drop it after (src/lib/sparql/emit-plan.f +CONDITION compares text only once written), leaving its rel and pieces: emit-test's equals family drops 2,306 implied conditions at k=2306, both-tests 837 of 877 FILTERs. Acceptance: a non-volatile FILTER or conjunct SAME-EXPRESSION? as an earlier one in its group or chain is skipped before any SQL is written; a volatile one is still evaluated each time; emit-test's equals, both-tests and digest equals peaks fall and none rises; emit-test and the PostgreSQL suite pass. Depends: none. Claim: unassigned.
