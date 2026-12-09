---
title: "Name the readers that repeat a node's parts"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:30:45.885452+01:00"
---

Problem: PART@ (src/lib/sparql/syntax.f ~:516) is 3.4-6.7% of a compile, called 7-79 times per node (/home/joel/carl-briefs/zen-load/compile-hunt3-table.txt). After the select names (habu-mark-the-select-938f5751), name lookups (habu-resolve-a-node-16b92233) and subtree walks (habu-walk-a-subtree-5f9f6274), 3.6-18.9 calls per node remain, 45-86% of each case's calls, from readers nobody has counted (/home/joel/carl-briefs/zen-load/rsdesign-out.md section 3). Acceptance: on q1388, q1274, q347, q953, star60, chain150, uni240 and bindc505, PART@ calls counted by the word that called the wrapper, with calls per distinct (node, part) for each, statements cmp-identical to the plain tree's; each word that reads a part again gets a dot stating its cause. Depends: habu-mark-the-select-938f5751.
