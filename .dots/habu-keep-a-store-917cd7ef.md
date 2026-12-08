---
title: "Keep a store's growth from rejecting queries"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T17:50:34.687870+01:00"
---

Problem: a statement may hold 512 reads (MOST, src/lib/sparql/syntax.f), and each source a pattern matches is one (CHECK-READS, +READ in src/lib/sparql/emit-binding.f), so a query that compiled is rejected once the store describes more sources: a 6 KB query Tender sent compiled against Zen's 62 sources and is rejected against 65. The limit stands for PostgreSQL's planner memory, which grows with the joins of one level, not with the reads of a whole statement: a 4 KB query of nested OPTIONALs took 8 GB. Acceptance: no count moves with the sources a pattern matches but those that bound the 1 MiB compile and the level sums that keep a statement's planning within 64 MB (each union arm a level); the compiler gives each statement the join search window PostgreSQL plans it under, and runs a group that would widen its level past 8 tables as a level of its own; every Zen corpus query that compiled against 62 sources compiles against 65 and 130, its statement changing only where a group is run apart or the window is below 8, none of those slower; each statement shape at its largest accepted size, and the 4 KB nested-OPTIONAL query, plans within 64 MB at its window, checked by a test beside sparql-test's planner-memory test. Depends: none.
