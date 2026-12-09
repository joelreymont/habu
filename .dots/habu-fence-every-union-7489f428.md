---
title: Fence every union a kept EXISTS joins
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:12:04.514612+01:00"
---

Problem: under an EXISTS PostgreSQL keeps as a SubPlan, an explicit SPARQL UNION ({ ?x <urn:a> ?y } UNION { ?y <urn:b> ?x }) and a join of two GRAPH sources are written unfenced, so PostgreSQL copies each nested SubPlan qual into every arm (2^K plan states for K levels), and a FILTER on a fenced union's column is written outside the fence, out of the arms' reach; texts in /tmp/carl-nest1g/q (c6, c11, c15, c16, m8). Acceptance: each such union under a kept level is fenced with its conditions inside, planning visits linear in K, index probes kept, answers equal; tests that fail on master. Depends: none.
