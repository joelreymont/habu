---
title: Judge each use of a literal by itself
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T15:36:37.405066+01:00"
---

Problem: what one use of a quotation hands it is charged to the quotation for every use, as a literal is one term (src/core/checker.f, rule C in the header). Each use below is right alone, and KH only ever hands its quotation a `[ -- ]`, but together they are rejected at `!` ("this quotation does more than the type that keeps it states"):

    : PN ( -- ) parse-name drop ;
    TYPED-VARIABLE KH [ [ -- ] -- ]
    : RN ( [ -- ] -- ) execute ;
    : AP ( [ [ -- parses ] -- ] -- ) drop ;
    : Z ( -- ) [: RN ;] dup AP KH ! ;

The same holds for `dup KH ! AP`, `['] RN dup AP KH !`, `[: ( [ -- ] -- ) execute ;]` in place of the literal, and `swap IF AP ELSE KH ! THEN`. `[: RN ;] AP [: RN ;] KH !` loads.

With `TYPED-VARIABLE X [ [ -- ] -- ]` and `TYPED-VARIABLE KR [ -- renders ]` these are safe and rejected for the same reason, the first two as E-LOCAL-ESCAPE, the last three as E-MISMATCH; with the literal written `[: ( [ -- ] -- ) drop ;]` the first loads:

    : H ( -- ) 5 {: x:n :} [: drop ;] 2 0 do dup X ! dup [: x drop ;] swap execute loop drop ;
    : H ( -- ) 5 {: x:n :} [: drop ;] begin dup X ! dup [: x drop ;] swap execute 1 until drop ;
    : H ( -- ) 5 {: x:n :} [: drop ;] 1 if dup X ! then [: x drop ;] swap execute ;
    : H ( -- ) [: drop ;] begin dup X ! dup [: ;] swap execute 1 until drop ;
    : H1 dup X ! KR @ swap execute ;  : Z ( -- ) [: dup KR ! execute ;] H1 ;

Acceptance: the programs above load; with `KH` run on a parsing quotation through a type that states none, each stays rejected; test/xt-effect-test.f "a literal kept and then run on a parsing quotation" is changed only if what it keeps is right; test/quotation-facts-test.f accepts no unsafe program.

Depends: none.

Claim: unassigned.
