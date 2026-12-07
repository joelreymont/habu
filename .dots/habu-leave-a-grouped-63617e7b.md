---
title: "Leave a grouped branch's unread reads out"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T16:43:12.121996+01:00"
---

Problem: a union grouped branch by branch on a predicate with a lookup reads the label by a scalar sub-select after GROUP BY, and still writes the LEFT JOIN (SELECT id, label FROM knowledge.node ...) AS tNp it no longer names; under COUNT(*) its FROM sub-select also lists the source columns nothing reads (s and every o column). { GRAPH z:offer { ?s ?p ?o } } UNION ... with COUNT and GROUP BY ?p over a store shaped like Zen's role graphs shows both in each branch. Acceptance: each branch joins and lists only what it reads; answers unchanged; planning and execution of the corpus's grouped unions no slower. Depends: none.
