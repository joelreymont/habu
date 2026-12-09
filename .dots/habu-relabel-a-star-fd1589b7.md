---
title: "Relabel a star's growing columns once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:51:06.661632+01:00"
---

Problem: a star of 60 triples (tools/sparql-profile.f star60) calls RELABEL (src/lib/sparql/emit-table.f) 59 times on one cols vector that grows by a column each time: 1,829 bindings relabelled, 2,641 COPIED calls, whose SQL-LEN recurses into child rels; 118 TAKEs of a binding onto itself remain from other TAKE callers (emit-table.f, emit-binding.f MERGE and JOINED, emit-reads.f). Acceptance: star60's RELABEL bindings, COPIED and SQL-LEN calls grow linearly with the star's triples (star30 against star60); no TAKE of a binding onto itself; same SQL for every statement; no peak up. Depends: none.
