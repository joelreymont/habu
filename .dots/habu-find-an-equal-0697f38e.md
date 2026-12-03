---
title: "Find a clause's needed column without a scan"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:09:43.537455+01:00"
---

Problem: src/lib/sparql/emit-plan.f +NEED walks every column the clause tests IS NOT NULL (NEEDS?) to drop a duplicate, then walks again to the list's tail, so a clause of n nullable columns costs O(n^2); +CONDITION already probes an index of digests past SCAN-MOST. Acceptance: +NEED finds an equal column by digest without a walk and appends without one, a compile with many nullable columns measured lower, SQL byte-identical. Depends: none.
