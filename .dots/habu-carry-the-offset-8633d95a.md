---
title: Reject a stepped null pointer passed through a callee
status: open
priority: 2
issue-type: task
created-at: "2026-09-19T18:48:15.577562+03:00"
---

Problem: a null pointer stepped by an offset loses its mark when it passes through a second generic word, so it certifies as an ordinary pointer. `: ID ( ^a -- ^a ) ; : W2 ( ^a -- ^a ) 8 + ID ; : F ( -- ^^n ) NULL-PTR W2 ; F @ @` certifies and stops with E-MEMORY-FAULT at address 8; with one wrapper, `: W1 ( ^a -- ^a ) 8 + ;`, the checker rejects it (docs/forth.md:1686, "An offset null"). TVK-MEET (src/core/checker.f:1255) drops the mark OFF-RIDE (:5201) carries when a callee's fresh type variable meets it. The mark sits on a type variable while being stepped is a property of the value, so raising the mark on the variable rejects good code. Decision: the mark is not extended; bounded byte stepping takes pointer stepping out of ordinary words, and this program goes with it. Acceptance: the program is rejected; the same route on an ordinary pointer, and every null idiom (a stepped header pointer beside a stored null, as in a vector's disposal), still certify in their replacement form; a test in test/compiler/base-pointer-arith-rejections.f holds the rejection and the controls. Depends: habu-bound-byte-stepping-01f99cb9. Claim: unassigned.
