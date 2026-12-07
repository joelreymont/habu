---
title: Compile a long FILTER after deep OPTIONALs within 1 MiB
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T00:01:00.386257+01:00"
---

Problem: on test/sparql/wide-store.json, SELECT * WHERE { ?s ?p ?o followed by 120 nested OPTIONAL { ?s <zen:has> ?oN and a closing FILTER(?a+...+?a = 0) of 4,164 terms (16,383 characters) maps over emit-test.f:1's 1 MiB for every compile of at most 16,384 characters (1,409,024 bytes measured before 54d63885); the 120 groups alone peak at 917,504 (opt-nested), so the cost adds up. Each nested OPTIONAL's item carries the columns of every level inside it, about 104 bytes a column, so the groups' records grow with the square of the depth. Acceptance: every such compile maps at most 1 MiB, and emit-test's opt-nested-sum family (stated predicate, size = sum terms at a fixed group count) passes at every accepted size. Depends: none. Claim: unassigned.
