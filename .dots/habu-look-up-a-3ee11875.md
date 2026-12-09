---
title: Look up a nest-wide binding in constant steps
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T23:42:16.778609+01:00"
---

Problem: in an EXISTS nest whose every level binds the same variable (each level FILTER EXISTS { OPTIONAL { ?o0 t:20 ?x } FILTER(?x != 5) ... }), each LOOKUP and LAYER-BINDING call folds JOINED over every visible binder of the variable (src/lib/sparql/emit-binding.f OUTER-BINDING, BINDER-BINDING), so a call at depth d costs time linear in d and the compile grows with the depth squared; scdesign2-out.md A11 kept the fold unmemoised for byte-identical statements. Acceptance: the per-call cost of those lookups does not grow with the nest's depth, and that nest's compile instructions are linear in its depth; statements identical; no peak up by more than one 64 KiB chunk; no accepted maximum down. Depends: none. Claim: unassigned.
