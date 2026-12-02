---
title: "Find a clause's condition without a scan"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T17:38:22.721396+01:00"
closed-at: "2026-12-02T18:58:46.115557+01:00"
---

Problem: WRITES? and CONDITION= (src/lib/sparql/emit-plan.f) scan a clause's conditions one by one, quadratic in a clause's conditions: 1,162 FILTERs in one clause compile in 27.0 ms against 21.4 with the per-clause tables they replaced. Acceptance: a condition is found without a scan of the clause; that query compiles no slower than 21.4 ms on the same core; every heavy family stays within 1 MiB; SQL unchanged. Depends: none.
