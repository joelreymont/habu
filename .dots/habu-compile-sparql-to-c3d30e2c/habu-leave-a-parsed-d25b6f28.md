---
title: "Leave a parsed SPARQL query's nodes as PARSE made them"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T21:24:10.985131+01:00"
closed-at: "2026-11-30T21:46:45.069037+01:00"
---

Problem: src/lib/sparql/emit.f TERM-PARAMETER writes parameter numbers into the parsed query's term nodes (moving a headed IRI's extra cells, 18 B a constant), and EMIT sets F-VOLATILE and F-BUILDS on them, on every COMPILE. Acceptance: COMPILE writes no byte of the parsed query's nodes, extras or side texts, which emit-test asserts; parameter numbers live in the plan; the flags are set once at PARSE. Depends: none.
