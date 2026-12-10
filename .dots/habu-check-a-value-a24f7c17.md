---
title: Check a value met with itself in time linear in its type
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T02:50:53.915531+01:00"
---

Problem: the installed engine checks `: W ( a -- [ a a -- ] ) drop [: 2drop ;] ;  : PICK2 ( a a -- a ) drop ;  : Z ( -- ) [: ;] W W W W W W W W W W W W W W dup PICK2 drop ;` in time that grows about 6x per two more W (d12 0.21 s, d14 1.25 s on master 2c32d07d, after the occurs check walks a shared part once); without `dup PICK2` the same program stays flat. Acceptance: its check time grows linearly with the count of W; every answer unchanged. Depends: none. Claim: unassigned.
