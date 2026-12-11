---
title: "Walk a subtree's term nodes from one list"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:37:27.274076+01:00"
---

Problem: +NODE-READS (src/lib/sparql/emit-reads.f:157) walks a whole subtree through NODE-PARTS (parse.f:293) each time its callers (emit-reads.f:185, :220, :258, :288, :1214) mark the reads of a FILTER, sub-SELECT or GROUP BY per item or level: q1388 3,888, q1274 2,932, q347 1,576 PART@ calls, 2.0-3.4 per distinct (node, part) (/home/joel/carl-briefs/zen-load/prd-table.txt); GROUP-HOLDS? (emit-fold), READ-ORDERED? (emit-item), READS-ANY? (emit-filter) and RAISES? (emit-alias) walk the same way. Acceptance: no memory kept per syntax node (a vector by node pushes emit-test's concat-ifs and opt-nested-sum past the 1 MiB cap, hunt rd1); each subtree's term nodes are found once per compile; those callers' PART@ calls per distinct at most 1.1 on the eight cases; statements identical; no peak up by more than one 64 KiB chunk. Depends: habu-compile-a-select-8fcd186e (its per-expression rebuild walks each SELECT subtree again; recount after it lands).
