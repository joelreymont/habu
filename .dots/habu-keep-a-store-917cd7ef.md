---
title: "Keep a store's growth from rejecting queries"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T17:50:34.687870+01:00"
---

Problem: a statement may hold 512 reads (MOST, src/lib/sparql/syntax.f), and each source a pattern matches is one (CHECK-READS, +READ in src/lib/sparql/emit-binding.f), so a query that compiled is rejected once the store describes more sources: a 6 KB query Tender sent compiled against Zen's 62 sources and is rejected against 65. The limit stands for PostgreSQL's planner memory, which grows with the joins of one level, not with the reads of a whole statement: a 4 KB query of nested OPTIONALs took 8 GB. Acceptance: no count moves with the sources a pattern matches: the 512 reads and patterns go, except inside an EXISTS or MINUS group nested in another, whose planning grows with the square of the depth in any SQL form (lvl-design-out.md, /home/joel/carl-briefs/zen-load/): there master's count and accepted depths stay; a statement is bounded by its text (16,384 characters), the compile's 1 MiB and PostgreSQL's 1,664 entries in one SELECT list, a list past which rejects the query at its position; every Zen corpus query that compiled against 62 sources compiles against 65 and 130, unchanged; each statement shape but those nests at its largest accepted size, and the 4 KB nested-OPTIONAL query, plans within 64 MB (sparql-test's LARGEST-PLANS). Depends: habu-run-sibling-exists-9bf1a7ac.
