---
title: Join two quotations whose inputs take different facts
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T03:36:55.907899+01:00"
---

Problem: a join of `[ [ -- ] -- ]` and `[ [ -- renders ] -- ]` (an if/else of two literals, /tmp/jerry-ralias/x/j1.f; master too) is E-MISMATCH: the join pairs the quotations' inputs as demanded on both sides (ROLE-FLIP of the join role), so their facts must be equal, though a value of either type is safe where the joined one takes only an input both accept. The checker-blowup programs /tmp/jerry-ralias g2 and g4 are rejected the same way once a type variable's quotation joins. Acceptance: j1.f, g2 and g4 load, and the joined quotation takes only an input both take (passing it a rendering quotation is rejected). Depends: none. Claim: unassigned.
