---
title: Write a BIND read several times once
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T16:59:03.302351+01:00"
---

Problem: a BIND's value is written into the SQL at each place that reads it, so one holding NOT EXISTS is a sub-select per read: four such BINDs of a query Tender used to send each added about 1.1 KB and a subplan per read. Acceptance: such a value is written and evaluated once per row where more than one place reads it, measured on a query of that shape, planned and executed; answers, errors and laziness of IF and COALESCE unchanged; no corpus query slower. Depends: none.
