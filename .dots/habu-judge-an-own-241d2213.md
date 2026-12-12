---
title: Judge a hand to an own input by the keeper that keeps it
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T09:43:24.991423+01:00"
---

Problem: a hand to a word's own input that the body keeps only later is judged, in QUOT-PAIR-AS's trial (QM-MAYBE, KT-*, OWN-KEPT?, DUE-SETTLE in src/core/checker.f), by the input's own stated type rather than by the keeper, so `defer RW ( -- renders )  TYPED-VARIABLE KR [ -- renders ]  : D ( [ -- ] n -- ) 0= IF drop [: RW ;] 1 recurse ELSE KR ! THEN ;` and the same arms swapped. Deleting the trial alone loses the rejections where the keep reaches the input through the block's scope and never through a cap: an OPAQUE family's field argument (`STRUCTURE eat<a> OPAQUE FIELD f [ a -- ] ;STRUCTURE` and, private, `: K ( eat<[ -- ]> -- ) EAT-UNMAKE [: parse-name type ;] swap execute ;`), an input the word returns, handed a parsing literal by RECURSE (`: P ( [ -- ] n -- [ -- ] ) 0= IF EXIT THEN drop [: parse-name drop ;] 0 recurse ;`), and a quotation inside a record or enum handed by RECURSE (`STRUCTURE box<a> FIELD v a ;STRUCTURE  : B ( box<[ -- ]> n -- ) 0= IF drop [: parse-name type ;] BOX:MAKE 1 RECURSE ELSE BOX:UNMAKE KV ! THEN ;` with `TYPED-VARIABLE KV [ -- ]`): each of these keeps must raise the kept term's cap so the flows judge the earlier hands, and RECURSE's links must reach quotations nested in an input's type. Acceptance: XE-LATER-KEEPERS in test/xt-effect-test.f is on and passes; the field-param-opaque, rec-kept-returned, rec-box-kept, rec-box-returned and rec-enum-kept rejections in test/diag-position-test.f keep their positions; the trial is gone; BOTH-WAYS in test/quotation-facts-test.f is true; xt-effect-test, diag-position-test and quotation-facts-test pass. Depends: none.
