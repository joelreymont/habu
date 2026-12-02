---
title: Find an equal SPARQL condition without a scan
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:09:43.537455+01:00"
---

Problem: src/lib/sparql/emit-plan.f +CONDITION walks every condition of the clause (WRITES?) to drop a duplicate, so a group of n FILTERs costs O(n^2): 890 FILTERs compile in 7.2 ms, 4.9 without the walk; +NEED rehashes every needed column (REL-HASH) per column added, as col keeps no digest. Acceptance: both find an equal entry by digest without a walk, the 890-FILTER compile measured lower, SQL byte-identical. Depends: none.
