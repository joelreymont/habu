---
title: "Answer a helper's call as its body inline where its inputs are unknown"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T10:40:56.157862+01:00"
---

Problem: in an unsigned definition a word that takes an input of unknown type binds the input to that word's type, so the value's own type is lost and a call of the helper is rejected where the same body inline loads, on the installed engine too. With `TYPED-VARIABLE K0 [ -- ]`, `: DROP2 ( a a -- ) 2drop ;`, `: MK8 ( -- u8 ) 65 ;`, `: MK32 ( -- u32 ) 70000 ;`, `: TAKE8 ( u8 -- ) drop ;`, `: TAKE32 ( u32 -- ) drop ;`:
- `: H {: p g :} p g DROP2 g ;  : Z ( -- ) [: parse-name drop ;] [: ;] H execute ;  : U ( -- ) ['] Z K0 ! ;`
- `: H {: p g :} p g DROP2 g K0 ! ;  : Z ( -- ) [: parse-name drop ;] [: ;] H ;`
- `: H {: p g :} p g DROP2 g ;  : Z ( -- ) MK32 MK8 H TAKE8 ;`
- `: H {: p g :} p g DROP2 g TAKE8 ;  : Z ( -- ) MK32 MK8 H ;`
- `: H {: p :} p TAKE32 p ;  : Z ( -- ) MK8 H TAKE8 ;`
- `: H {: p :} p TAKE32 p TAKE8 ;  : Z ( -- ) MK8 H ;`, rejected inside H

Acceptance: each loads as its inline form does; each with a value its body may not take (a parsing quotation where K0 keeps it, a u32 where TAKE8 takes it) is rejected at the call; a helper handed two quotations a callee keeps is still bounded by that callee; a declared signature, a tick and a literal still state one type per letter; no word a consumer loads today is rejected; a test holds the helper and inline forms. Depends: the flows feature ("Judge quotation facts along flows") on master. Claim: unassigned.
