---
title: "Find a relation's binding by variable without a walk"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:30:45.867989+01:00"
---

Problem: FIND-VAR (src/lib/sparql/emit-binding.f ~:327) walks a relation's bindings per call; on chain150 2,140 calls walk 227,741 entries (6.9% of the compile), MERGED-VALUES (emit-reads.f ~:606) is quadratic in the bindings, and MEET-READ, GATED?, +PROJECTED and MEET each walk up to ~22,000 (/home/joel/carl-briefs/zen-load/compile-hunt3-table.txt). Acceptance: no caller's walk grows with the bindings times the calls; compile memory not above master's peak; statements identical. Depends: none.
