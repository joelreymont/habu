---
title: "Read a syntax node's parts once per caller"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:30:45.885452+01:00"
---

Problem: PART@ (src/lib/sparql/syntax.f ~:513) is 3.4-6.7% of a compile, called 9-44 times per distinct (node, part) (q1388 9.3x, star60 44x; /home/joel/carl-briefs/zen-load/compile-hunt3-table.txt). Acceptance: the callers that repeat it read each part once (or the layout decodes cheaper), counts per node near 1-2, statements identical. Depends: none.
