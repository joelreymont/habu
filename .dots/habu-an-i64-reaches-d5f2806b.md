---
title: An i64 reaches a u8 input through any word declared n
status: open
priority: 1
issue-type: task
created-at: "2026-11-10T13:32:12.588988+02:00"
---

Problem: `n` passes to and from every integer type, so any word declared `n` hands a wide value to a narrower input. With `: U8C ( u8 -- ) . ;`, each of these is accepted:

- `: X ( n -- ) U8C ;`, `300 X` prints 300.
- `: X ( -- ) 300 3 0 ?do loop U8C ;`, `X` prints 300.
- `: ID ( n -- n ) ;`, `: X ( i64 -- ) ID U8C ;`.
- `: X ( i64 bool -- ) if drop 5 else then U8C ;`.

`cell` passes to and from both `i64` and `addr`, which do not pass to each other, so a word declared `cell` carries an address into an `i64`: with `: CID ( cell -- cell ) ;`, `: X ( addr -- i64 ) CID ;` loads, while `: X ( addr -- i64 ) ;` is rejected. A generic call's verdict then turns on its argument order: with `STRUCTURE by<a> FIELD x a ;STRUCTURE` and `defer GK ( by<[ a -- ]> by<[ a -- ]> a -- by<[ a -- ]> )`, `: Z ( by<[ addr -- ]> by<[ cell -- ]> u32 -- by<[ i64 -- ]> ) GK ;` loads and the same with its first two inputs swapped is rejected, because the generic join ranks `cell` above `i64` and `addr` while the flow lets it into both.

Cause: INT-WIDENS? (src/core/checker.f:3442) and CON-OK? (:3476) answer true for `n` against any integer type, in both directions, and bind nothing; the joins CF-JOIN-D (:23647) and CF-CARRIED= (:24029) rest on them.

Settled: any integer passes to `n`. `n` into a fixed-width input needs a conversion, except a literal that fits. `i64` is fixed-width, so `n` into `i64` needs `>I64`. `n` into `addr` is rejected. A join of `n` with a fixed-width type gives `n`. Every integer type and `addr` pass to `cell`; `cell` into `i64` needs `>I64`, and into `addr` a `CAST:` the program declares, so `cell` sits above `i64` and `addr` in the flow as in the generic join. At a loop, entry `n` with back edge `u8` is sound, and entry `u8` with back edge `n` is the narrowing; a literal's known value is dropped at loop entry.

Acceptance: each program above is rejected at the call that narrows, the joins in either arm order, and each is a test through the load.

- A literal, a constant or a `[char]` that fits stays accepted, in a body and at top level (`: X ( -- ) [char] A U8C ;`, `char A U8C`), and so does `: COUNTED ( n -- n ) {: c:n :} 0 c [: 1+ ;] TIMES ;`.
- `[: U8C ;] 300 APPLY1R`, with `APPLY1R ( [ a -- ] a -- )`, is rejected as `300 [: U8C ;] APPLY1` is.
- With P1 and PICK1 words that keep one of two values of one type, `: X ( u8 -- ) 300 swap P1 U8C ;` and `: X ( u8 -- u8 ) 300 [: PICK1 ;] KUP ;` are rejected.
- With EQ2 a word that takes two values of one type, 65 and a `u8` are accepted in either order.
- A cell that is `jbox<n>` on one path and `jbox<i64>` on the other, and a quotation whose row holds `n` on one path and `i64` on the other, are rejected in either arm order.
- `: X ( addr -- i64 ) CID ;` is rejected.
- A generic call's verdict does not depend on its argument order where `n` or `cell` meets a fixed-width type: GK's call above, both ways.
- `c,` and `c!` declare the same type for the byte they store (`c,` says `n`, `c!` says `u8`).
- An `i64` stored in a raw variable does not reach a `u8` input without a conversion.
- A join of two fixed widths gives the wider where it holds both: `: JOIN16 ( ^u8 bool -- u16 ) if c@ else drop 7 >U16 then ;` loads (today E-MISMATCH `then takes u16; the stack holds u8`).

Depends: none. Claim: unassigned.
