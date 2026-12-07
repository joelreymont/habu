---
title: "Say that case arms leave different depths"
status: open
priority: 3
issue-type: task
created-at: "2026-11-10T13:31:22.403124+02:00"
---

Problem: `: X ( n n -- n ) case 1 of 5 5 endof 2 of 5 endof endcase ;` is rejected at the second `endof` with "`endof` takes n n; the stack holds n n n" and the help "give `endof` n n: convert or replace the value before it", which does not say that the arms differ. An `if` says "the if and else arms leave different stack depths" (MD-ARMS-DEPTH, src/core/render.f:1547). Cause: only the if joins call CF-ARMS-DEPTH (src/core/checker.f:24020).

Acceptance: a case arm that leaves another depth than the arms before it, at `endof` and at `endcase`, is rejected with a message, label and help that say so, in prose and in JSON; test/diag-position-test.f holds the token, the rows and the message of each.

Depends: none. Claim: unassigned.
