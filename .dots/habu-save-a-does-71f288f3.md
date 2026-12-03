---
title: Reject a pointer an empty does> forges
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T09:00:33.670303+01:00"
---

Problem: an empty does> clause over plain allot, such as `create 1 cells allot does> ( -- ^^u8 ) ;`, declares its cell as holding a pointer (src/core/pointer-storage.f relies on this for its own definers), but that cell is neither scratch nor marked, so image save neither nulls nor relocates a pointer stored there. The same empty clause also turns an integer into a pointer or an executable token: `: FORGE ( n -- ) create , does> ( -- ^^u8 ) ; $1000 FORGE P1 : R1 ( -- u8 ) P1 @ c@ ;` loads and faults E-MEMORY-FAULT at run time, as does a `does> ( -- ^[ -- ] ) ;` clause. Acceptance: an empty does> clause that declares a pointer, an execution token or a pointer cell over storage pointer-storage.f's marked forms did not lay is rejected at its clause, with the declared PTR-*/TYPED-* forms named as the repair; a test shows both FORGE shapes rejected and pointer-storage.f's own definers certified. Depends: none. Claim: unassigned.
