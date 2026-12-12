---
title: "Write a FILTER inside the fence that holds its variable's read"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T06:41:42.703746+01:00"
---

Problem: src/lib/sparql/emit-fold.f writes a group's FILTERs in the level's WHERE after its head and fences, so a FILTER fixing a variable (= or IN of constants, EQUALS-CONSTANT?) cuts its reader only when the reader lands in the level's head; a reader written in a LATERAL fence past WIDEST-WINDOW reads unrestricted rows and the FILTER applies after (review of change lmvsotvz, F1: SELECT ?x WHERE { VALUES ?v { <urn:a> } ?x <urn:q> <urn:c> . ?z <urn:r> ?v . ?x <urn:p1> ?o1 . ... ?x <urn:p8> ?z } on STAR-STORE, the reader in LATERAL t12, WHERE t12.v2 IN (t.id($12))). Ranking a fixed end above constant ends was rejected: a VALUES of plain literals would outrank a selective constant IRI. Acceptance: a FILTER whose variables a fence's reads bind is written inside that fence, so the reader's FROM item is restricted wherever it lands; that statement's reader restricted in its fence; emit-test, sparql suite and the PostgreSQL tests pass. Depends: none. Claim: unassigned.
