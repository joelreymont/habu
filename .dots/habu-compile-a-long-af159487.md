---
title: Compile a long FILTER after deep OPTIONALs within 1 MiB
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T00:01:00.386257+01:00"
---

Problem: on test/sparql/wide-store.json, SELECT * WHERE { ?s ?p ?o followed by 120 nested OPTIONAL { ?s <zen:has> ?oN and a closing FILTER(?a+...+?a = 0) of 4,164 terms (16,383 characters) maps 1,409,024 bytes, over emit-test.f:1's 1 MiB for every compile of at most 16,384 characters; the 120 groups alone peak at 983,040 and the sum alone at 671,744, so the cost adds up; above about 65 groups the longest sum that fits crosses 1 MiB. Acceptance: every such compile maps at most 1 MiB, and emit-test's opt-nested-sum family (stated predicate, size = sum terms at a fixed group count) passes at every accepted size. Depends: habu-free-an-optional-b9fd5aa3. Claim: unassigned.
