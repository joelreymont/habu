---
title: "Start a star walk's answer before its whole walk"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T14:35:18.741622+01:00"
---

Problem: where the outer row or a constant gives a '*' walk's end, ANSWER (src/lib/sparql/emit-walk.f) joins the seed to the steps by UNION, which removes duplicates, so PostgreSQL finishes the whole walk before its first row, though an EXISTS or a LIMIT needs one. Only a walk whose seed is read keeps the two apart by a test and joins them by UNION ALL. Acceptance: an EXISTS and a LIMIT 1 over a '*' walk from a given end read a count of rows that does not grow with the walk; answers unchanged. Depends: habu-run-a-nest-63b67192. Claim: unassigned.
