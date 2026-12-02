---
title: Write a clause with a false condition as false
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T18:20:16.036755+01:00"
closed-at: "2026-12-02T18:58:46.663356+01:00"
---

Problem: a clause one of whose conditions is `false` still writes its other conditions beside it, as in a VALUES of one constant a `values` column cannot hold: `(SELECT WHERE sparql.in(NULL::jsonb,ARRAY[$1]::jsonb[]) AND false)`; the text is dead and PostgreSQL folds it at every plan. Acceptance: such a clause writes `false` alone, its parameters still numbered; answers unchanged. Depends: none.
