---
title: "Find a relation's binding by variable without a walk"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:30:45.867989+01:00"
---

Problem: lookups in a fold relation's bindings still walk them per element through FIND-VAR (src/lib/sparql/emit-binding.f ~:342): ANCHORED? (emit-arms.f ~:79), PROBED-ALWAYS? (emit-fold.f ~:1326), MINUS-STEP's SHARING and +BOUND-BOTH (emit-fold.f ~:924, ~:946), ADOPT-ALL (emit-table.f ~:1251), GATED-SIDE (emit-fold.f ~:619) and MEET (emit-binding.f ~:1769), each from a group binding more than WALK-MOST variables; and BOUND-NOW (emit-fold.f ~:1505) rebuilds the bound vector over every variable per call (624,912 steps in 1,651 calls on emit-test's heaviest compile). Acceptance: no caller's walk grows with the bindings times the calls; compile memory not above master's peak; statements identical. Depends: none.
