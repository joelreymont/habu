---
title: Nest a SPARQL query to any depth
status: open
priority: 2
issue-type: task
created-at: "2027-01-02T12:08:48.283220+01:00"
---

Problem: the SPARQL parser rejects the 257th group or expression inside another (src/lib/sparql/lex.f NEST), because the parser, the validator, the compile and Zen's run each call themselves once a level on the task's stack. Acceptance: no fixed depth: each walk keeps its place in the query's arena, or a query too deep for the stack is rejected by the throw a stack overflow gives, at its place, with nothing else of the task lost; shown 10,000 deep in a task's default stack. Depends: none. Claim: unassigned.
