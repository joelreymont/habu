---
title: "Count an EXISTS under || in a statement's planning"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T03:41:56.150446+01:00"
---

Problem: 32 nested FILTER(false || EXISTS { ... }) compile to 5,903 characters of SQL whose planning took a PostgreSQL backend past 8 GB, yet the compiler accepted it: its planning count misses an EXISTS that is not a whole FILTER conjunct. Acceptance: such nests plan within the compiler's count, measured with KB-ON at each depth up to the 512-pattern limit, and one is rejected only where it truly needs more than 64 MB; no Zen corpus statement slower. Depends: none.
