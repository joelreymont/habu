---
title: Reject ptr-field over a scalar pointee
status: open
priority: 1
issue-type: task
created-at: "2026-09-17T19:56:10.890714+03:00"
blocks:
  - habu-declare-the-tools-a6847327
---

Problem: `ptr-field`'s entry `( ^a n -- ^^b )` leaves `b` free, and the checker rejects only a raw base at the token (src/core/checker.f:21334 RAW-FIELD-BASE?), so an integer passed through a parameter or a scalar cell comes back as a pointer. `create V 16 allot : F ( ^a -- ^^u8 ) 0 ptr-field ; : GO ( n -- n ) V ! V F @ NULL-PTR - ; 77 GO .` prints 77; with `c@` on the result it faults. `TYPED-VARIABLE T n 77 T ! : G ( -- n ) T 0 ptr-field @ NULL-PTR - ;` and `PTR-VARIABLE V : POKE ( n -- ) V byte-view cell-view ! ;` then `V @` do the same. A base whose pointee the token does not yet fix does it through a quotation or a loop: `: HOOK ( -- ^[ -- n ] ) V [: 0 ptr-field @ ;] execute ;`, and `64 map-anon drop dup 0 ptr-field 2 0 do drop dup 0 ptr-field swap drop V swap loop nip @`. src/lib/byte-buffer.f:37 DATA-FIELD keeps its mapping pointer in the caller's raw header this way, so a stripped image can hold a dead address. Design: `ptr-field` rejects a base whose pointee is not a pointer, a `data-base k +` base included, naming the kind (parameter, scalar cell, DATA region, null, family or quotation); `byte-view` rejects a base whose pointee is a pointer, an unfenced type variable or a quotation; `cell-view` gets no rule; both are E-RAW-CELL-PTR. `PTR-FIELD:` (src/core/structures.f:85) goes, storage definers use a private `CAST:`, only storage the rule rejects is migrated, and the rejections land last. Acceptance: each program above is rejected at its token, with tests in test/compiler/raw-cell-pointer-rejections.f; a mapped pointer stored in `create C 8 allot` through such an F, and a BUF over a raw header filled at load, are rejected naming the cell, tested in test/aot-shifted-bytes.f; declared pointer cells still certify; docs/forth.md states the rule. Depends: habu-declare-the-tools-a6847327. Claim: unassigned.
