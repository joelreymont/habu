---
title: Reject a callable whose output row is implicit
status: open
priority: 2
issue-type: task
created-at: "2026-10-30T17:24:59.406195+02:00"
---

Problem: a callable parameter that names the stack below its inputs but not below its outputs makes a word that defines and that the calls tried cannot use. `: KEPT ( R [ R n -- n ] -- n ) 7 swap execute ;` is accepted, and both calls tried are E-MISMATCH, "callable row escape", at the call, far from the fault. Naming both, `: KEPT ( R [ R n -- S n ] -- S n ) 7 swap execute ;`, works. The rejection comes from HOLD-ESCAPE? (src/core/checker.f:5716) and QUOT-PAIR (:5792). Acceptance: the definition is rejected at the callable parameter whose input stack is named and whose output stack is not, with a help that says to name the output stack; if some call of this shape is sound and accepted, the rule tells the two apart and that call is a test; the form with both named, and a callable that names neither, still certify; tests stand beside the related shapes in test/checker-soundness-suite.f; docs/forth.md "Rules learned by rejection" and the card state the rule. Depends: none. Claim: unassigned.
