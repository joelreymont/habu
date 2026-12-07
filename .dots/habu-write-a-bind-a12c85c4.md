---
title: Write a BIND read several times once
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T16:59:03.302351+01:00"
---

Problem: a BIND's value is written into the SQL at each place that reads it, so one holding NOT EXISTS is a sub-select per read: in Zen corpus query 1627 (zq-tender.jsonl line 1081) ?many, ?ft, ?fg and ?lt each add about 1.1 KB and a subplan per read. Acceptance: such a value is written and evaluated once per row where more than one place reads it, measured on query 1627's planning and execution; answers, errors and laziness of IF and COALESCE unchanged; no corpus query slower. Depends: none.
