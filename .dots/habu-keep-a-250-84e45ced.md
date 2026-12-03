---
title: Keep a 250-branch grouped compile within 1 MiB
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T23:52:51.675010+01:00"
---

Problem: on master 209693ac, 250 UNION branches of ?s ?p ?o GROUP BY ?p over a Zen store description (62 sources) map 1,081,344 bytes (PARSE-IN plus COMPILE-IN, ARENA:PEAK), over the settled 1 MiB for a compile of up to 16,384 characters (query 8,952 characters); found by the D8 review. Acceptance: the cause measured, then the compile maps at most 1 MiB for every query up to 16,384 characters in that family, statements unchanged. Depends: none.
