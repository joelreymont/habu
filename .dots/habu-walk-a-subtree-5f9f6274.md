---
title: "Walk a subtree's reads once per fold"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T16:44:51.669215+01:00"
---

Problem: the reads analysis walks the same subtrees again at each fold: NODE-PARTS (src/lib/sparql/parse.f ~:293) through +NODE-READS (emit-reads.f ~:116) runs 2,170 times on 379 distinct nodes on q1388, 1,382/265 on q1274, 932/222 on q347 (/home/joel/carl-briefs/zen-load/compile-hunt3-table.txt; /home/joel/carl-briefs/zen-load/rsdesign-out.md). Acceptance: a node's reads are computed once per fold level and reused; statements identical; no peak up; no accepted maximum down. Depends: habu-mark-the-select-938f5751.
