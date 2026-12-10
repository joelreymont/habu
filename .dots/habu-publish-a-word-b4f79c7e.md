---
title: Publish a word with a nested type in time linear in it
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:23:52.412878+01:00"
---

Problem: an unsigned word returning a type that reuses one quotation term at every level is published in time that grows per path: `: W ( a -- [ a a -- ] ) drop [: 2drop ;] ;  : Z [: ;] W W W W W W W W W W W W W W ;  : Y ( -- ) Z drop ;` takes 0.86 s with 12 W and 12.95 s with 14 on the installed engine. Acceptance: its check time grows linearly with the count of W; every answer unchanged. Depends: none. Claim: unassigned.
