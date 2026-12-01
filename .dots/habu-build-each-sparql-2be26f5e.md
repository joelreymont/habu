---
title: Cut the CPU of a SPARQL union's first pass
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T10:39:25.734853+01:00"
---

Problem: a source union's first pass (UNION-COLUMNS in src/lib/sparql/emit.f) builds each branch in full, its FROM text, WHERE conditions and slot SQL text included (SOURCE-BRANCH, SLOTS-SQL, JOINS), though it reads only the branches' bindings (variable, shape, always, term, spread) and their SQL lengths; and REDUNDANT-READS finds every redundant read at once where REDUNDANT? was asked per read. Walk and node queries over 8 to 32 plain sources compile 6-8% slower than at commit 19d360f2, before branches were built per use: SELECT * WHERE{BIND(<urn:x> AS ?v0) ?v0 (!<urn:p:0>)* ?v5} over 32 sources takes 563 cpu-us against 522, about 29 of it the first pass's builds and 17 the eager REDUNDANT-READS. Acceptance: that query and SELECT ?v1 ?v5 WHERE{OPTIONAL {?v0 <urn:p:1>|(!<urn:p:0>+)? ?v5, ?v3 . } }, over 2, 8 and 32 sources of one table and of one table each with its own rows and subject shape, compile in no more CPU than at 19d360f2 (least of 9, after a process's first compile); statements unchanged; every compile within 1 MiB. Depends: none. Claim: unassigned.
