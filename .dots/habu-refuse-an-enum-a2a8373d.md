---
title: Reject an enum value named like an immediate word
status: open
priority: 2
issue-type: task
created-at: "2026-11-03T11:13:56.669956+02:00"
---

Problem: ENUM and SUMTYPE accept a variant named like an immediate word, which no MATCH can then name. `package PX public ENUM load include other ;ENUM : N ( PX:load -- n ) MATCH PX:load include OF 1 ENDOF other OF 2 ENDOF ;MATCH ; ;package` is rejected at the match, E-MATCH-UNTERMINATED ("ends with a `MATCH` open"), which blames a match that is closed; `require` does the same, and so does `SUMTYPE load VARIANT include ;VARIANT VARIANT other n ;VARIANT ;SUMTYPE`. `always` works. The fault is the declaration's: its name checks (src/core/type-family.f VARIANT-REQUIRE :2014, src/core/sumtype.f TDECL-REQUIRE-VARIANT-NAME :699) ask for keywords, numbers, reserved types and taken families, never for an immediate word. Acceptance: ENUM and SUMTYPE reject, at the variant's name, one that resolves to an immediate word in the declaring scope, with a message that says it is an immediate word and cannot be a MATCH arm; the engine's own declarations still load; test/enum-decl-suite.f and test/type-decl-suite.f each hold a rejected case. Depends: none. Claim: unassigned.
