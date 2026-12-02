---
title: Group a keyed slot on its key column
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T00:59:51.465190+01:00"
---

Problem: GROUP BY over a slot whose value column a row function computes per row and whose key column identifies it (Zen's predicate: col predicate, a label found per row, key col p) groups on the value column (GROUP-KEY in src/lib/sparql/emit-aggregate.f copies the binding UNKEYED), so every row pays for its value. On Zen's sized fixture the count per predicate's direct branch, with hashagg on, takes 39.0 ms parallel and 69.3 serial grouped on the label, 29.1 and 49.5 grouped on p with the label found once per group. The key set holds only the names a query mentions, so nothing in a description gives a key's value. Acceptance: such a GROUP BY groups on the key column and finds each group's value once; answers equal; a new description member, if the design needs one, is named by Joel. Depends: none. Claim: unassigned.
