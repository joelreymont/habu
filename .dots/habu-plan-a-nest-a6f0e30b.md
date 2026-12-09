---
title: Plan a nest of EXISTS over unions in bounded time
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T04:42:51.442287+01:00"
---

Problem: 69 nested FILTER EXISTS { ?oN <urn:a> ?oN+1 ... } on a store whose predicate reads a UNION ALL of two tables compile to one statement whose plain EXPLAIN ran past 7 minutes on PostgreSQL 18 and ignored pg_cancel_backend and pg_terminate_backend (the cluster needed an immediate stop), on master and with the union meet fix alike; so the compiler accepts a statement whose planning never ends and that no statement_timeout stops. Query, SQL and data: /home/joel/carl-briefs/zen-load/nest69/ (nest69.rq, Mnest69.sql, setup.sql). Acceptance: the PostgreSQL 18 code that runs without an interrupt check, cited; every nest depth the compiler accepts plans within 64 MB and is cancellable, or is rejected; answers equal master's where master answers; no Zen corpus statement slower. Depends: none.
