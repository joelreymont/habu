---
title: "Free an OPTIONAL's filters before a nested EXISTS"
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T23:07:49.082529+01:00"
---

Problem: a FILTER EXISTS inside an OPTIONAL that also holds other FILTERs compiles while every enclosing level keeps its group records and compiled FILTERs: k levels of FILTER EXISTS { ?o0 zen:has ?o1 OPTIONAL { ?o1 zen:has ?o2 FILTER(?o2!=0) ... FILTER(?o2!=9) FILTER EXISTS { ... } } } on emit-test's wide store are accepted at k=68 with a peak of 1,081,344 bytes, past HEAVY-MAP (src/lib/sparql/emit-test.f); the same nest with no FILTER beside the EXISTS peaks at 851,968. EXISTS+ (src/lib/sparql/emit-fold.f) frees the EXISTS group's records only before the group's own FILTERs compile, never before an OPTIONAL's inside it. Acceptance: that nest is a heavy family in TEST-HEAVY and maps at most HEAVY-MAP at every accepted size. Depends: none. Claim: unassigned.
