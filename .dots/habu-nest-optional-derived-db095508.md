---
title: Nest OPTIONAL derived tables in linear SQL
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T22:50:08.027169+01:00"
---

Problem: an OPTIONAL group that AS-IS? (src/lib/sparql/emit-item.f) does not join as it is becomes a derived table: SUBSELECT re-projects every binding of every deeper level and +OPTIONAL-TABLE (emit-fold.f) relabels them all, so nesting k of them writes SQL and maps memory with k squared. Two kinds still do: a KNOWN binding (OPTIONAL { ?s ?qi ?oi ... } over a source with a constant predicate: 64 deep maps 1,146,880, 80 deep, 2,089 characters, 1,671,168, both accepted) and MET-SPREAD? (OPTIONAL { ?s <zen:of> ?vi } OPTIONAL { ?s <zen:has> ?vi . ?s <zen:has> ?wi ... } on test/sparql/wide-store.json: 40 deep, 3,240 characters, maps 1,245,184). Both break the 1 MiB emit-test.f:1 states. Acceptance: nested OPTIONALs of both kinds compile to SQL linear in depth; a heavy family per kind within HEAVY-MAP; answers unchanged. Depends: none.
