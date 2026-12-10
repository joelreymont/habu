---
title: Keep a deep nest of unions cancellable
status: open
priority: 1
issue-type: task
created-at: "2026-12-09T11:12:04.514612+01:00"
---

Problem: PostgreSQL 18.6 copies a WHERE test holding a subquery into every arm of a UNION ALL it flattens, so K nested EXISTS levels over two-armed unions give a plan whose shutdown walk (ExecShutdownNode, which checks for no interrupt) visits about 3^K nodes. A two-armed explicit UNION at depth 12, 14 and 16 runs 0.36, 1.0 and 5 s; at depth 20 the statement ran past 90 s with statement_timeout at 5 s, and neither pg_cancel_backend nor pg_terminate_backend ended it, so one query holds a server process until the server restarts. Habu accepts this form past depth 30. Unfenced under a SubPlan: an explicit UNION (GROUP-UNION-STEP, src/lib/sparql/emit-fold.f), GRAPH ?g over two or more graphs (WHOLE-OF, emit-union.f), +GATED's branches (emit-binding.f). Acceptance: every accepted nest ends in time linear in its depth or is ended by statement_timeout; no Zen corpus statement slower; a test that fails on master. Depends: none.
