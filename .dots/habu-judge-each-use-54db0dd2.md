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

Acceptance: the five programs load; with `KH` run on a parsing quotation through a type that states none, each stays rejected; test/xt-effect-test.f "a literal kept and then run on a parsing quotation" is changed only if what it keeps is right; test/quotation-facts-test.f accepts no unsafe program.

Depends: none.

Claim: unassigned.
