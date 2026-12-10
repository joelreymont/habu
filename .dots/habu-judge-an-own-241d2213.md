---
title: Judge an own input by its own block, not its class
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T09:43:24.991423+01:00"
---

Problem: with the flows feature, `TYPED-VARIABLE X0 [ [ -- parses ] -- parses ]  : H ( [ -- ] -- ) [: ( [ -- ] -- ) execute ;] dup >r execute r> X0 ! ;  : Z ( -- ) [: parse-name drop ;] H ;` is rejected at `!` while the keep-first order (`dup X0 ! execute`) loads, breaking the flows design's one answer whatever the order (installed rejects both orders). Cause: OWN-INPUT? and OWN-KEPT? in src/core/checker.f decide own input and keeping from the resolved block var, a scope class BLOCK-PAIR merges both ways on every pair, so a hand of H's input to the literal's input makes the literal's copies answer own input afterwards; reading the term's own block instead breaks the literal handed to RECURSE then kept (U in test/xt-effect-test.f), so the relation needs a direction. Acceptance: H loads in both orders with Z, and inline; `TYPED-VARIABLE X0 [ [ -- ] -- ]  : P ( [ -- ] n -- ) 0= IF drop [: parse-name drop ;] 1 recurse ELSE [: ( [ -- ] -- ) execute ;] dup >r execute r> X0 ! THEN ;` stays rejected (its literal runs P's input and is kept where nothing is allowed); U loads; the rec-kept, rec-kept-joined and rec-kept-run rejections in test/xt-effect-test.f keep their positions; xt-effect-test and quotation-facts-test pass. Depends: the flows feature ("Judge quotation facts along flows") on master. Claim: unassigned.
