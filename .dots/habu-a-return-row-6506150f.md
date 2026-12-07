---
title: "Say that match arms leave different return cells"
status: open
priority: 3
issue-type: task
created-at: "2026-11-10T20:13:39.335682+02:00"
---

Problem: after `require src/lib/adt/option.f`, `: X ( option<n> -- ) MATCH option none OF 1 >r ENDOF some OF drop ENDOF ;match r> drop ;` is rejected at the second `ENDOF` as E-MATCH-BRANCH-JOIN, "bad match: branch output mismatch", with the help "make every `OF` arm that continues leave the same stack types at its `ENDOF`". The arms leave the same stack types; only their return cells differ. `then` and `endof` say so: E-RETURN-STACK, "return stack: the paths that meet here leave different return cells". Cause: MATCH-ACCUM (src/core/checker.f:24640) sets MD-JOIN for any failed join, so the return row's own reason is not given.

Acceptance: the program is E-RETURN-STACK at the second `ENDOF`, with the message and help of the other joins; arms whose data rows differ stay E-MATCH-BRANCH-JOIN; test/diag-position-test.f holds the program, and the case join it does not hold yet: `: X ( n -- ) case 1 of 5 >r endof 2 of endof endcase ;`, E-RETURN-STACK at the second `endof`.

Depends: none. Claim: unassigned.
