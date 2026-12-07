---
title: Bind forge quantifiers by the argument, not the context
status: open
priority: 2
issue-type: task
created-at: "2026-10-29T21:26:44.790360+02:00"
---

Problem: a generic fetch of raw memory returns whatever type its caller declares. After `require src/lib/memory.f : GETP ( ^a -- a ) @ ; : NEWC ( -- ^a ) 1 MEM:CELLS-ALLOC-COUNT MEM:ALLOC-CELLS ;`, `: G3 ( -- [ -- ] ) NEWC GETP ; G3 execute` certifies and crashes (SIGSEGV), `: G2 ( -- ^n ) NEWC GETP ; G2 @` certifies and faults at null, and with `DEFTYPE hnd` both `: G1 ( -- hnd ) NEWC GETP ;` and `: E1 ( ^hnd -- hnd ) NEWC tuck = drop @ ;` certify, forging a handle; in E1 a pointer comparison alone gives the raw block its type. A linear result, a store wrapper and `variable V … V GETP` are already rejected. Acceptance: at a call, a callee's type variable that stands only beneath `^` or a storage family in its inputs and bare in its outputs is bound by the argument's pointee; a raw pointee stays raw and the context never chooses it; comparing two pointers binds no pointee. Tests: G1, G2, G3 and E1 are rejected, the three rejected forms stay rejected, and generic accessors over typed pointers and spans still certify. The fetch paragraph of docs/forth.md states the rule. Depends: habu-decide-linear-safety-ed03eec8. Claim: unassigned.
