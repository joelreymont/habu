---
title: Write a SPARQL union first without wrap links
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T18:23:57.263620+01:00"
---

Problem: a source union written by one pass (WRITE-FIRST in src/lib/sparql/emit.f; NODE-TABLE writes the same way through +FOLDED and CLOSE-FORMS) links each native column value of every branch between its wrap's open and close rels (WRAP-OF, +OPEN-VALUE), because a column's form is final only after the last branch: two 32-byte pieces per branch per native column, two 64-byte rels per wrap and the wrap vector stay in the compile's lasting texts even when no column ends a term (a union of 2 branches and 2 id columns keeps 648 bytes more than the same union written after its columns are folded). Acceptance: a union written in one pass keeps no more lasting bytes than the same union written after its fold, each branch still built once, statements unchanged. Depends: none. Claim: unassigned.
