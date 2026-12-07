---
title: "Write a union's column aliases once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:15:47.196735+01:00"
---

Problem: each branch of a UNION ALL writes its columns' aliases (`NULL AS vK`, `… AS vK`), though PostgreSQL names the columns from the first branch alone; flattening a union that is a union's branch lengthened 25 sparql-test statements by 4 to 129 bytes because each flattened leaf writes `NULL AS vK` for each column the inner union did not bind. The casts stay: PostgreSQL resolves a UNION chain's types pairwise, left to right, so `SELECT NULL UNION SELECT NULL UNION SELECT 1` fails. Acceptance: no branch after the first writes a column alias; answers unchanged; no sparql-test statement longer than master's before the flattening. Depends: none.
