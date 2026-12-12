---
title: Plan a SPARQL query near its floor
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T12:57:09.368391+01:00"
---

Problem: planning (src/lib/sparql/emit.f STATEMENT) takes 3.22 ms of a 3.37 ms compile of Tender's similar-lots query (1,186 syntax nodes, 22,333 bytes of SQL) on an X925 core, about 20 syntax-tree reads per node; writing the SQL takes 0.04 ms. Joel 2026-11-30: "you must be relentless in making this engine simple and efficient". Acceptance: each pass's work per node measured; each recomputation removed where that lowers the compile's instructions net of the source it adds; SQL byte-identical. Depends: none.
