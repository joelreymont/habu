---
title: Compile a long FILTER after deep OPTIONALs within 1 MiB
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T00:01:00.386257+01:00"
blocks:
  - habu-compile-an-optional-878b1a9c
  - habu-measure-what-near-8307c6bf
---

Problem: on test/sparql/wide-store.json, SELECT * WHERE { ?s ?p ?o followed by 120 nested OPTIONAL { ?s <zen:has> ?oN and a closing FILTER(?a+...+?a = 0) of 4,164 terms (16,383 characters) maps 1,343,488 bytes, over emit-test.f:1's 1 MiB for every compile of at most 16,384 characters. The groups grow linearly but heavily: each nested OPTIONAL holds 6,554 bytes for 727 bytes of SQL, about two thirds of it plan state the groups keep to the compile's end (bindings vectors, clauses, spreads); the sum adds about 49 bytes of parse nodes and 33 of text a term. Acceptance: every such compile maps at most 1 MiB, and emit-test's opt-nested-sum family (HEAVY-OPT-NESTED-SUM, today 126 groups of `?s ?p`) instead nests 120 groups of the stated predicate (HEAVY-HAS-PATTERN) and passes at every accepted sum size. Depends: habu-compile-an-optional-878b1a9c, habu-measure-what-near-8307c6bf. Claim: unassigned.
