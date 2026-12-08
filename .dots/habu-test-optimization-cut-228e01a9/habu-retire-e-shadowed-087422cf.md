---
title: Retire E-SHADOWED-ARITY once own records are read by symbol
status: closed
priority: 3
issue-type: task
created-at: "2026-10-03T22:23:00.063915+03:00"
closed-at: "2026-12-08T10:02:42.577892+01:00"
close-reason: no one shown to meet it
---

Problem: E-SHADOWED-ARITY rejects a public definition whose private twin in the same package moves a different number of cells, even when the public one is named in full and nothing is ambiguous: `package P private : F ( n n -- n ) + ; public : P:F ( n -- n ) 1 + ; ;package`. The rule (src/core/checker.f:18661 SHADOW-ARITY-CK, called from src/core/check-walk.f:1553 and :3827; docs/forth.md:336-349, docs/forth-card.md:93) exists because a definition's contract was read through its bare tail, which binds the private word; KEEP-ARITY, the reader it protected, is no longer in src. Acceptance: it is established whether anything still reads a definition's contract by its bare tail, through a public and private twin, a qualified definition, a redefinition in one package and a forwarder in the same package. If nothing does, the check, its code and its docs are deleted and the rejections in test/shadowed-arity-test.f become programs that load and run the right word. If something does, the comment at the check says what it guards, and the qualified form either loads or is rejected for a reason that is true of it and documented. A test holds the qualified case either way. Depends: none. Claim: unassigned.
