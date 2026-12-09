---
title: Look up a nest-wide binding in constant steps
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T23:42:16.778609+01:00"
---

Problem: in an EXISTS nest whose every level binds the same variable (np4a's reproducer: each level FILTER EXISTS { OPTIONAL { ?o0 t:20 ?x } FILTER(?x != 5) ... }; /home/joel/carl-briefs/zen-load/np4a-report.txt), each LOOKUP and LAYER-BINDING call costs 10.2k, 20.3k and 36.4k instructions at k = 21, 42 and 63 (src/lib/sparql/emit-binding.f SCOPE-BINDING, OUTER-BINDING, BINDER-BINDING's JOINED fold over every level, and the PLAN-MERGES search), so the compile grows with k squared; scdesign2-out.md A11 kept the fold unmemoised for byte-identical statements. Acceptance: the per-call cost of those lookups does not grow with k, and that nest's compile instructions are linear in k; statements identical; no peak up by more than one 64 KiB chunk; no accepted maximum down. Depends: none. Claim: unassigned.
