---
title: "Keep a store's growth from rejecting queries"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T17:50:34.687870+01:00"
---

Problem: a statement may hold 512 reads (MOST, src/lib/sparql/syntax.f), and each source a pattern matches is one (CHECK-READS, +READ in src/lib/sparql/emit-binding.f), so a query that compiled is rejected once the store describes more sources: a 6 KB query Tender sent compiled against Zen's 62 sources and is rejected against 65. The limit stands for PostgreSQL's planner memory, which grows with the joins of one level, not with the reads of a whole statement: a 4 KB query of nested OPTIONALs took 8 GB. Acceptance: what drives planner memory is measured over the statement's shapes and the limit counts that; every query of the Zen corpus that compiled against 62 sources compiles against 65 and against twice as many; no query within the limit takes more planner memory than the worst one accepted today. Depends: none.
