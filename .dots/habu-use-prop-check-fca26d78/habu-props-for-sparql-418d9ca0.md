---
title: Properties for SPARQL plans
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T10:13:25.387797+01:00"
---

Problem: SPARQL emit's order-dependent choices (src/lib/sparql/emit-arms.f, OPTIONAL over UNION) are reached by two fixed W3C cases. Acceptance: results unchanged when triple patterns are reordered, UNION branches swapped, groups regrouped or filters split, on the existing cluster; parser rejects syntax mutations it should. Depends: none.
