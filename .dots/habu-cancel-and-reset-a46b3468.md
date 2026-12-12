---
title: Cancel and reset a connection whose deadline expires
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T06:14:24.130841+01:00"
---

Problem: an expiry of PG:DEADLINE! (E-DEADLINE, src/lib/pg.f:123) outside a COPY or a pipeline sends the server no cancel, leaves the statement pending and the transaction open, and PG:LIVE? still answers true (pg.f:36-39, :1628-1638, :3236-3237, :3297-3311); a later transaction throws E-TRANSACTION and a statement E-STATEMENT on that live connection, and its locks stay held until PG:CLOSE. Found from Maki (rv-stopb2-report.md, 2026-12-12): a Maki job runner whose claim's pg_advisory_xact_lock wait passed its deadline kept the lock idle in transaction, and every other runner's claim then timed out behind it, so no job was claimed until a restart. Reproducer: two connections; A takes pg_advisory_xact_lock(1) in PG:WITH-TRANSACTION and holds it; B sets DEADLINE! 300 ms and takes the same lock in PG:WITH-TRANSACTION: B throws -9560 after 300 ms with PG:LIVE? true; after A commits, B's backend holds the lock idle in transaction; B's next transaction throws -9255 and a plain statement -9259; a third connection D times out behind B; only B's PG:CLOSE frees the lock. Acceptance: after an expiry the connection either is usable again with no statement pending and no transaction open (cancelled and drained to ReadyForQuery, the transaction rolled back) or is closed and reports not live, decided for every operation kind (simple, extended, COPY, pipeline, CANCEL), held by a pg test of the reproducer. Depends: none. Claim: agent=tim (from Maki; hunt pgdead proposes the change). 
