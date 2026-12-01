---
title: Declare SPARQL parameter types to PostgreSQL
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T21:24:11.099489+01:00"
closed-at: "2026-12-01T06:35:46.756715+01:00"
---

Problem: a SPARQL statement names every parameter twice, once where it is used and once in src/lib/sparql/emit.f +TYPES's CTE t0, which only types it: 23,573 of the 66,950 B statement for 4,101 IN constants. t0 exists because src/lib/pg.f EXEC-START sends PQsendQueryParams no parameter types and emission may drop a parameter's only use. Acceptance: SPARQL:COMPILE hands its caller each parameter with its PostgreSQL type, which the caller stages through a new src/lib/pg.f word PG:TYPED+ ( connection str n -- ); t0, +TYPES and +ARRAY are gone and each parameter appears once in the statement; the w3c tests, sparql-test and Zen's SPARQL tests return the same rows. Depends: none.
