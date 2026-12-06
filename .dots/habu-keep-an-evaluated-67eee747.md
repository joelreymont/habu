---
title: Keep an evaluated alias chain under 1 MiB
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T23:47:05.073014+01:00"
---

Problem: each evaluated alias (+EVALUATED, src/lib/sparql/emit-alias.f; RAND, UUID, STRUUID, a value-building call or SQL past MOST-COPIED) reads its relation through a CTE whose select list names every live binding again (CTE-TABLE), so k evaluated aliases write O(k^2) columns: SELECT with 241 (UUID() AS ?aN) is accepted and maps 3,145,728 bytes, over HEAVY-MAP and the 1 MiB promise of syntax.f's MOST-CHARS. Acceptance: k evaluated SELECT expressions and k evaluated BINDs map at most HEAVY-MAP at every accepted k, as emit-test heavy families, with SQL growing linearly in k. Depends: none. Claim: unassigned.
