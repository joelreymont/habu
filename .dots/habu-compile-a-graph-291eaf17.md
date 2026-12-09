---
title: Compile a GRAPH filter beside a five-triple join
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T03:41:56.095597+01:00"
---

Problem: SELECT * WHERE { <urn:n:2> <urn:e> ?v5 . ?v3 <urn:a> ?v0 . ?v3 <urn:v> <urn:n:5> . ?v0 <urn:n:6> ?v4 . ?v5 <urn:c> ?v4 . GRAPH <urn:n:2> { ?v3 <urn:c> ?x . FILTER(BOUND(?v3)) } } faults while compiling (E-MEMORY-FAULT at 0x10 in LASTS?, src/lib/sparql/statement.f: a null rel's texts are read) on a store whose urn:c sources are derived tables, one per graph; without any one triple or the FILTER it compiles. Acceptance: it and its nested forms compile and answer as SPARQL says; a test fails without the fix. Depends: none.
