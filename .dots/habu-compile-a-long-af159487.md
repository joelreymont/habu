---
title: Compile a long FILTER after deep OPTIONALs within 1 MiB
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T00:01:00.386257+01:00"
---

Problem: on test/sparql/wide-store.json, SELECT * WHERE { ?s ?p ?o followed by 120 nested OPTIONAL { ?s <zen:has> ?oN and a closing FILTER(?a+...+?a = 0) of 4,164 terms (16,383 characters) maps 1,146,880 bytes, over emit-test.f:1's 1 MiB for every compile of at most 16,384 characters. At its peak 849,788 bytes are live, most of them statement text (278,364, from statement.f NEW-CHUNK), parse nodes (234,376, segs.f SEG-ENSURE) and SQL records (101,824, statement.f NEW-REL), and 140,768 sit idle as region spare blocks. Acceptance: every such compile maps at most 1 MiB, and emit-test's opt-nested-sum family (HEAVY-OPT-NESTED-SUM, today 126 groups of `?s ?p`) instead nests 120 groups of the stated predicate (HEAVY-HAS-PATTERN) and passes at every accepted sum size. Depends: none. Claim: unassigned.
