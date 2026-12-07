---
title: Keep a subquery column an EXISTS substitutes
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T16:14:45.633693+01:00"
---

Problem: a sub-select directly in an EXISTS meets its projected columns with the outer bindings (SUBSTITUTED src/lib/sparql/emit-table.f, from SELECT-ITEM emit.f), but +SUBQUERY-READS (emit-reads.f) does not mark that read, so READ-AFTER? (emit-alias.f) calls the value unread and +ALIAS leaves out one that is volatile, built or over 4,096 bytes: VALUES ?l { 'a' 'B' } FILTER EXISTS { SELECT (UCASE('b') AS ?l) WHERE {} } then keeps both rows instead of 'B' alone (found by reading, not run). Acceptance: every value an EXISTS sub-select projects under a name bound outside is tested against it, whatever its kind; a test shows it; other statements unchanged. Depends: none.
