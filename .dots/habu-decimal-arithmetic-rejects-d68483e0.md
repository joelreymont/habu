---
title: "DECIMAL arithmetic rejects results past PostgreSQL numeric's whole digits"
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T11:02:10.613091+01:00"
---

Problem: SET rejects text past MOST-WHOLE (131072) whole digits (src/lib/decimal.f CHECK-LIMITS), but ADD and MUL (and DIV once it lands) can make a number past it, whose TEXT+ then SET rejects, though TEXT+'s comment says SET of its text gives back the value; PostgreSQL numeric rejects such a result (value overflows numeric format), as MUL already rejects a scale past MOST-DECIMALS. Acceptance: ADD, MUL and DIV reject a result past MOST-WHOLE whole digits with a DECIMAL code and leave the first number as it was; tests show each rejection and the largest admitted result. Depends: habu-multiply-divide-and-50d95663. Claim: unassigned.
