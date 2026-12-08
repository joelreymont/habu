---
title: Say why an entry fact rejects a pair
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T01:16:43.886431+01:00"
---

Problem: a quotation that runs the program's entry, where its address must have exactly the slot's type, is rejected with two equal types. With `defer NP ( a -- ^a )  : WP ( ^[ n -- ] -- ) drop ;  : MAIN ( -- ) ;`, `: W ( n -- ) drop [: 0 > drop MAIN ;] NP WP ;` says `WP` takes ^[ n -- ]; the stack holds ^[ n -- ]. The difference is CTL-ENTRY, which the types do not print (QUOT-PAIR, src/core/checker.f). Acceptance: the message says that the quotation runs the entry and the slot's type does not let it, in the form the other fact messages have; a test/xt-effect-test.f case holds it. Depends: habu-give-a-quotation-babb45c0. Claim: unassigned.
