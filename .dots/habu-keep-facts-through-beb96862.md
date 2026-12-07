---
title: "Judge a returned quotation parameter as kept"
status: open
priority: 2
issue-type: task
created-at: "2026-11-25T19:34:25.751223+01:00"
---

Problem: a quotation a word returns must have a type that states each of its facts (docs/forth-card.md:217-225), but a declared parameter that is handed back is not judged so. With `TYPED-VARIABLE KV [ -- ]`:

- `: PASSQ ( [ -- ] -- [ -- ] ) ;  : USE ( -- ) [: parse-name drop ;] PASSQ KV ! ;` loads, and running KV's quotation swallows the next source token. `[: parse-name drop ;] PASSQ execute` in a `( -- )` word loads too.
- `: TIE ( [ -- ] [ -- ] n -- [ -- ] ) 0= IF drop ELSE nip THEN ;`: in a `( -- )` word, `[: parse-name drop ;] KV @ 0 TIE execute` is E-MISMATCH at TIE, and `KV @ [: parse-name drop ;] 0 TIE execute` loads. The verdict turns on the argument order.

Cause: `KEEP-INNER` (src/core/checker.f:3857, called for each row of a signature at :10554) marks as kept only the quotations inside a quotation, so a top-level parameter that is also an output is not recorded as kept. `QUOT-PAIR` (:5792, its `keeps` at about :5802) reads the state of the wanted quotation's block variable, and in TIE that state comes from whichever argument was met first.

Acceptance: the load and tools/check.f reject each of these four calls with E-MISMATCH at PASSQ or TIE, in either argument order; with `[ -- parses ]` stated in the signatures and the slot, the same calls load. A diag-position case holds it.

Depends: none. Claim: unassigned.
