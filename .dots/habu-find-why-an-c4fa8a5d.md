---
title: "Say that a variant's name is never one letter"
status: open
priority: 2
issue-type: task
created-at: "2026-11-11T13:34:29.166486+02:00"
---

Problem: a one-letter variant is rejected with a reason that does not say so: `ENUM csdone x y ;ENUM` is E-BAD-DECLARATION "name is reserved or already taken" at `x`, though nothing is called x; `xx` is admitted. VARIANT-REQUIRE (src/core/type-family.f:2014) asks RESERVED?, which takes every one-letter name, because one letter is a type variable. docs/forth.md:1223-1226 shows `VARIANT x` as a reserved or taken word without giving that reason, and docs/forth-card.md says nothing. Acceptance: the rejection of a one-letter variant, in ENUM and in VARIANT, says that a name needs more than one letter because one letter is a type variable; docs/forth.md and the card state the rule; the rejection is tested. Depends: none. Claim: unassigned.
