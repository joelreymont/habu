---
title: Make a pointee under a family argument invariant
status: open
priority: 2
issue-type: task
created-at: "2026-09-18T19:56:21.631069+03:00"
---

Problem: a pointee is invariant (docs/forth.md:1587) and a bare `^u8` given as `^n` is rejected, but under a family argument bytes pass as cells. `package BXT public STRUCTURE bx<a> FIELD p ^a ;STRUCTURE ;package : RD ( BXT:bx<n> -- n ) BXT-BX:UNMAKE @ ; : MK ( ^u8 -- BXT:bx<u8> ) BXT-BX:MAKE ; : GO ( -- n ) s" helloworld!" STR:DATA MK RD ; GO .` certifies and prints 8245940763182785896, eight bytes of text read as a cell; on a shorter block the read leaves it. `: W ( SPAN:span<u8> -- SPAN:span<n> ) ;` certifies too, and src/lib/span-test.f:139 (STW-OPEN) and :151 (STW-MINT) assert that such crossings are accepted. Acceptance: a family argument that stands for a pointee is invariant in both directions, so each program above is E-MISMATCH; SPAN:BYTES stays the explicit crossing from cells to bytes; STW-OPEN and STW-MINT become rejections, STW-MINT2 (:152) stays one, and every site in the tree and its consumers that relied on the crossing goes through SPAN:BYTES; tests in test/compiler hold the structure and the span in both directions; the span section of docs/forth.md and the header of src/lib/span.f state the rule. Depends: none. Claim: unassigned.
