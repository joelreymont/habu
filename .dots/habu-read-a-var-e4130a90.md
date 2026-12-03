---
title: Read a variable from a SPARQL results binding
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T16:53:39.710381+01:00"
---

Problem: kai's command files each define VALUE$ privately to read a variable's value from a SPARQL 1.1 Query Results JSON binding. Acceptance: SPARQL:VALUE$ ( JSON:value str ^ARENA:arena -- str ) (name: Joel 2026-12-03) answers the variable's decoded value in the arena, empty when the binding leaves it unbound, loadable without the query engine; kai can drop its VALUE$. Depends: none. Claim: unassigned.
