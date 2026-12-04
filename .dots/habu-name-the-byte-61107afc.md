---
title: Name the byte that breaks an IRI in a SPARQL rejection
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T20:12:21.421456+01:00"
---

Problem: a query writing <audit firm> (Zen load proof, query 146) is told 'expected a variable, IRI, prefixed name or literal, found `<`', never that the space is the fault: src/lib/sparql/lex.f IRI-AHEAD? fails at the space and the parser's MISSING (terms.f) shows the generic text. Acceptance: a term or IRI position holding < followed by IRI bytes, a byte no IRI holds and a > on the same line is rejected at that byte, saying to write it percent-encoded (%20 for a space); src/lib/sparql/syntax-test.f holds it. Depends: none. Claim: unassigned.
