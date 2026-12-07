---
title: Tell a plain column by its kind, not its text
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T00:52:16.972211+01:00"
---

Problem: STORED? (src/lib/sparql/emit-expression.f, QUIET? on master) tells a plain column from a computed value by how its text lies in the statement arena, so a column whose text crosses a chunk counts as computed and its statement takes the longer form. Found by reading, not reproduced. Acceptance: the answer comes from what the expression is, whatever chunk its text is in; a query built so that a column's text crosses a chunk writes the same statement as one whose text does not. Depends: none.
