---
title: Keep a 250-branch grouped compile within 1 MiB
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T23:52:51.675010+01:00"
---

Problem: a union of GRAPH branches, { GRAPH z:offer { ?s ?p ?o } } UNION ... with (COUNT(?o) AS ?n) and GROUP BY ?p, over a store of 62 sources shaped like Zen's role graphs (said rows, seven o columns), maps 1,114,112 bytes at 245-252 branches (250 is 8,064 characters), over the settled 1 MiB for a compile of up to 16,384 characters; COUNT(*) maps 1,048,576. Each branch costs about 4 KB. Acceptance: the cause measured, then the compile maps at most 1 MiB for every query up to 16,384 characters in that family, a heavy family in emit-test shows it, statements unchanged. Depends: none.
