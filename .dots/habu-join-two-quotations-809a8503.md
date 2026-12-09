---
title: Join two quotations whose inputs take different facts
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T03:36:55.907899+01:00"
---

Problem: a join of `[ [ -- ] -- ]` and `[ [ -- renders ] -- ]` (an if/else of two literals, /tmp/jerry-ralias/x/j1.f; master too) is E-MISMATCH: the join pairs the quotations' inputs as demanded on both sides (ROLE-FLIP of the join role), so their facts must be equal, though a value of either type is safe where the joined one takes only an input both accept. The checker-blowup programs /tmp/jerry-ralias g2 and g4 are rejected the same way once a type variable's quotation joins, and so are joins of two literals whose own bodies bound their inputs to quotations of different facts (/tmp/jerry-ralias6/fj1.f a branch, fj2.f a loop's back edge, fj3.f SAME), which the installed Habu loads. Acceptance: j1.f, g2, g4 and fj1-fj3 load, bj.f in the same directory stays rejected, and the joined quotation takes only an input both take (passing it a rendering quotation is rejected). Depends: none. Claim: unassigned.
