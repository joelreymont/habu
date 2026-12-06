---
title: Nest OPTIONAL derived tables in linear SQL
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T22:50:08.027169+01:00"
---

Problem: an OPTIONAL group that becomes a derived table (SIDE-ITEM, src/lib/sparql/emit-item.f:559; AS-IS? :579 fails on a KNOWN binding or MET-SPREAD?) has SUBSELECT re-project every binding of every deeper level and +OPTIONAL-TABLE (emit-fold.f:141) relabel them all, so nesting k such OPTIONALs writes SQL and maps memory with k squared (measured for BIND levels: 1,310,720 at depth 24, 8,159,232 at 68). Acceptance: nested OPTIONALs of every kind that SIDE-ITEM takes compile to SQL linear in depth; a heavy family per kind within HEAVY-MAP. Depends: none. Claim: unassigned.
