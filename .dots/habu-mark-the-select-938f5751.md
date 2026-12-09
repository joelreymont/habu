---
title: "Mark the SELECT's names once per query node"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:30:45.927296+01:00"
---

Problem: NEEDED (src/lib/sparql/emit-reads.f ~:540) reaches +NAMES-READ through +LOW-READS (~:487) for every item: star60 calls it 118 times on 1 node, bindc505 505 times; 5.6% and 3.0% of a compile, ITEM-NEEDED 7.5% on bindc505 (/home/joel/carl-briefs/zen-load/compile-hunt3-table.txt). Acceptance: the select level's names marked once per query node and the marks copied, as LOWER-MARKS does; statements identical. Depends: habu-write-a-bind-a12c85c4.
