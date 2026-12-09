---
title: "Find a relation's binding by variable without a walk"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:30:45.867989+01:00"
---

Problem: on emit-test these lookups still walk more than 16 bindings. SCOPE-BINDING (emit-binding.f ~:1851) walks every layer down to none: 191,503 walks over 16, longest 200 (scdesign-out.md items 11 and 12). Its LAYER-BINDING (emit-binding.f ~:1836) walks the layer from the variable's first binding to its end at each lookup: 106,196 walks over 16, longest 40 (no design item covers it). BOUND-NOW (emit-fold.f ~:1798) rebuilds the bound vector over every variable per call. Acceptance: no caller's walk grows with the bindings times the calls; compile memory not above master's peak; statements identical. Depends: none.
