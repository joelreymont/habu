---
title: "Count a member's keys when they are read"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T01:27:50.538678+01:00"
---

Problem: src/lib/sparql/emit-item.f:1332-1335 +TERM-PLACES runs ONE-ELEMENT? and a {} compare on a member's keys text at every search of every compile, though the keys are read once per compile (rec5h-report.txt: 306 searches on q953). Acceptance: the element count is taken from ARRAY?'s walk at read and kept on the member; +TERM-PLACES reads it; statements identical; q953 and q1381s compile instructions down; no corpus case slower past 1 in 10,000. Depends: none. Claim: unassigned.
