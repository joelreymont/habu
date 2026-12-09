---
title: "Keep a WHERE's columns as long as the WHERE"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T01:06:59.898427+01:00"
---

Problem: a path walk that takes the rest of its group as a CTE (src/lib/sparql/emit-walk.f REST) puts the group's relabelled columns in a region of its own; JOIN-WALK's JOIN-TABLE then records them in the group's WHERE (emit-plan.f CLAUSE-COL), and KEEP-COLUMNS copies out the bindings alone and ends the region. A later meet compares against freed text: 12 of 3,180 random queries end the compile in E-MEMORY-FAULT, and others look a column up in what took its place. Reproducer, on emit-test.f SHARED-ROW-STORE: SELECT ?s { ?a <urn:a> ?b { OPTIONAL { ?a <urn:a> ?c { ?a <urn:a> <urn:x1> . ?c <urn:b> * ?s . ?b <urn:b> ?d . ?c <urn:a> ?d } UNION { ?a <urn:a> ?a . <urn:x1> <urn:a> ?a } <urn:x1> <urn:a> ?d } } }. Acceptance: no clause holds text of a region that ends before it; with freed regions overwritten, the emit and pg suites and a random run compile with no fault. Depends: none.
