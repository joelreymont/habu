---
title: "Keep a store's growth from rejecting queries"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T17:50:34.687870+01:00"
---

Problem: a statement may hold 512 reads (MOST, src/lib/sparql/syntax.f), and each source a pattern matches is one (CHECK-READS, +READ in src/lib/sparql/emit-binding.f), so a query that compiled is rejected once the store describes more sources: a 6 KB query Tender sent compiled against Zen's 62 sources and is rejected against 65. The limit stands for PostgreSQL's planner memory, which grows with the joins of one level, not with the reads of a whole statement: a 4 KB query of nested OPTIONALs took 8 GB. Acceptance: no count moves with the sources a pattern matches: the 512 reads and patterns go, and a statement is rejected only when its counted planning passes 64 MB; the statement needs no setting from its caller: it is planned under PostgreSQL's default join_collapse_limit and from_collapse_limit of 8, a level holds at most 8 tables and the rest go in fenced runs of 4, and a statement over the budget in that form is compiled once more with levels of at most 4 before it is rejected; every Zen corpus query that compiled against 62 sources compiles against 65 and 130, its statement changing only where a level passes 8 tables, none of those slower; each statement shape at its largest accepted size, and the 4 KB nested-OPTIONAL query, plans within 64 MB, and a VALUES of 480 variables in a UNION of 800 empty branches (8,014,961 bytes of SQL) does or is rejected, checked by a test beside sparql-test's planner-memory test. Depends: habu-run-sibling-exists-9bf1a7ac.
