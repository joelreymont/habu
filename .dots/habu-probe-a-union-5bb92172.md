---
title: Probe a union an EXISTS joins to a sibling
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T12:31:16.502472+01:00"
---

Problem: in an EXISTS PostgreSQL keeps as a SubPlan, a union joined to a sibling pattern on a variable the outer row does not bind is read by scanning its arms instead of probing them. FILTER (EXISTS { ?o0 <urn:a> ?m . { ?m <urn:a> ?o1 } UNION { ?o1 <urn:b> ?m } } || ?o0 = <urn:n:1>) reads 5.3M rows over 5,999 outer rows on a store with an index on every column, and two nested levels pass 20 s; the same without Habu's OFFSET 0 fences, so the fences are not the cause (forms SJ, SK, SQ of /tmp/carl-uf9/deep/sj.py). Acceptance: the cause read from the plan; such a level's rows read grow with the sibling's matches, not with the arms' tables; answers equal; no Zen corpus statement slower. Depends: none.
