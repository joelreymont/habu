---
title: "Resolve a node's plan variable once per frame"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T16:44:51.659283+01:00"
---

Problem: a node's plan variable is resolved again at each use: FIND-IN (src/lib/sparql/emit-binding.f ~:112, through VAR/VAR-IN) is called 1,472 times on 306 distinct (node, frame) pairs on q1388, 1,810/300 on chain150, 1,212/120 on star60, 1.8-2.9% of a compile; EACH-CELL (emit-item.f ~:1658) resolves the same VALUES header node once per row (/home/joel/carl-briefs/zen-load/compile-hunt3-table.txt, rsdesign report /home/joel/carl-briefs/zen-load/rsdesign-out.md). Acceptance: each (node, frame) resolved once where it is read repeatedly; statements identical; no peak up; no accepted maximum down. Depends: none.
