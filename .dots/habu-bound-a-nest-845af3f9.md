---
title: Bound a nest of unions by its variables
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:02:04.248505+01:00"
---

Problem: a query of nested UNIONs whose innermost group binds many variables maps several MiB to compile: 63 levels of {?a y:of ?b}UNION{ around 100 BINDs (2,748 characters) map 4.5 MiB, the same under GRAPH 4.8 MiB, and src/lib/sparql/syntax.f promises at most 1 MiB for a query of at most 16,384 characters. Each level appears to keep a binding for every inner variable (src/lib/sparql/emit-item.f +BUILT leaves a group that is one UNION, or that keeps its branches, in the enclosing storage), so memory grows with levels times variables, where the 512 reads bound only their sum. A lesser case: 250 nested groups around about 1,000 FILTERs inside an OPTIONAL map 1.1 MiB. Acceptance: these and their neighbours compile in at most 1 MiB or are never built; statements unchanged; a heavy family in emit-test.f holds each shape. Depends: 84e45ced.
