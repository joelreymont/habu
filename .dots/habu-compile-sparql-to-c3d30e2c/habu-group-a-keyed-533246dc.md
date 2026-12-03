---
title: Group a keyed slot on its key column
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T00:59:51.465190+01:00"
---

Problem: GROUP BY over a slot whose value column a row function computes per row and whose key column identifies it (Zen's predicate: col predicate, a label found per row, key col p) groups on the value column (GROUP-KEY in src/lib/sparql/emit-aggregate.f copies the binding UNKEYED), so every row pays for its value. On Zen's sized fixture the count per predicate's direct branch, with hashagg on, takes 39.0 ms parallel and 69.3 serial grouped on the label, 29.1 and 49.5 grouped on p with the label found once per group. A probe of the source's own `from` per group is planned by PostgreSQL as LIMIT 1 over a seq scan (6.5 ms per key on Zen's predicates) and keeps the partial serial, so the host names the function: a key's optional `"value": f` (Joel 2026-12-03), f(k) the slot's value in every row whose key column holds k. Acceptance: a GROUP BY on a slot whose key has a `value` groups on the key column and calls f once per group, the partial still parallel; answers equal. Depends: none. Claim: unassigned.
