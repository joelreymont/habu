---
title: "Keep an evaluated operand's construct in its record"
status: open
priority: 2
issue-type: task
created-at: "2026-11-16T07:48:23.368663+01:00"
---

Problem: an operand that fails to resolve in text evaluated inside a definition gets a record that has lost the construct that read it. In

    : X ( -- ) ;
    defer D ( -- )
    : MK ( -- ) s" P" EFFECT:EMPTY define-word s" ['] X is if" evaluate-closed postpone ; ;
    MK

the record is "`if` is a keyword, not a word", with help to name a word defined with `:` … `;` that uses `if`, which no `is` target can satisfy. The same `['] X is if` written in a body gets "`if` names no word" with the `defer` help.

Cause: `DEF-PREFIX-BIND` (src/habu/interpreter.f:2102) sends every failure to `UNDEFINED` (:377).

Acceptance: an evaluated operand that fails to resolve gets the record its construct gives when written in a body; a test pins the `is` case.

Depends: none. Claim: unassigned.
