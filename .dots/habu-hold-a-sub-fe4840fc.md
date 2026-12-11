---
title: Hold a sub-SELECT on a binder reached through a chain
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:06:55.849774+01:00"
---

Problem: HOLD-SELECT (src/lib/sparql/emit-fold.f) holds a sub-SELECT on a variable only where HELD-ELSEWHERE? finds a binder that BINDER? takes: a given end, a column r or the substitution binds always, or one the enclosing sub-SELECT projects; an item restricted only through other items of the run (a given end, then items meeting it, then the binder) is not taken, so the sub-SELECT joins as an unrestricted derived table there (corpus UX-N5's shape). Acceptance: a sub-SELECT whose variable an item binds that a chain of meets restricts from a given end is held on it; no corpus statement reads more rows or more than 1.10 times master's instructions, plain and grown. Depends: none. Claim: unassigned.
