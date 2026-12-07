---
title: "Walk a statement's outer reads once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:45:42.758921+01:00"
---

Problem: READ-AFTER? (src/lib/sparql/emit-alias.f:280) runs the whole NEEDED walk (emit-reads.f:378) for every alias, 65 times on corpus query zq-tender:1081 (12.8% of its compile CPU); only +FOLD-READS depends on the alias, +QUERY-READS, +AROUND-READS and +LOW-READS (about 11%) repeat. Acceptance: the outer reads are found once per frame; statements unchanged; compile CPU measured before and after. Depends: none.
