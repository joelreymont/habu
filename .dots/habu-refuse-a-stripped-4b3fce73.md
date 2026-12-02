---
title: Call the engine's definers without PROVIDED-XT cells
status: open
priority: 2
issue-type: task
created-at: "2026-11-13T11:06:59.126654+02:00"
---

Problem: src/habu/interpreter.f INSTALL-EVALUATE (:3408-3422) fills PROVIDED-XT cells at load, from runtime.f:30 and linker.f:4877, never in a stripped image, and words reach DEFINE-RUN, ITEM-RUN, CHILD-RUN, TYPE-OP, LBUF:TYPED-VARIABLE-NODE and the other run words only through an `execute` of a cell: src/core/effect.f:24, :63, :93, :99 (EFFECT:OP, EFFECT:ITEM, EFFECT:VARIABLE-OF, define-word), src/core/sumtype.f:1549, :1554, :1561 (TYPE-DECL:TDECL-CHILD), src/core/layout-buffer.f:116, :488 (LBUF:SEAL-NAME), src/core/arena.f:25, src/core/dynamic-storage.f:138, src/lib/error.f:497, src/lib/task.f:1693, :1701, src/compiler/workspace.f:85, :98 and src/lib/ffi-abi.f:1998. A load-order hook (docs/design.md "Machinery being replaced") hides each callee from the link and the checker. The link: src/habu/link-band.f UNSAFE-NAME? rejects a stripped program that reaches create, evaluate, literal or compile,, but a stripped program does not hold the cells, so one calling EFFECT:EMPTY, EFFECT:CALL, EFFECT:VARIABLE-OF, LBUF:SEAL-NAME or define-word links and dies with SIGSEGV (rc 139), at pc 0. Acceptance: the definers call the engine's run words by plain calls, with no PROVIDED-XT cell; a stripped program that calls a definer is rejected at link as one calling create is, and a test builds one. Depends: none. Claim: unassigned.
