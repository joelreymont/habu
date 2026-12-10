---
title: Check a value met with itself in time linear in its type
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T02:50:53.915531+01:00"
---

Problem: the installed engine checks `: W ( a -- [ a a -- ] ) drop [: 2drop ;] ;  : PICK2 ( a a -- a ) drop ;  : Z ( -- ) [: ;] W W W W W W W W W W W W W W dup PICK2 drop ;` in time that grows about 6x per two more W (d12 0.21 s, d14 1.25 s on master 2c32d07d, after the occurs check walks a shared part once); without `dup PICK2` the same program stays flat. Two separately built values of that type met at PICK2 (`[: ;] W ... W [: ;] W ... W PICK2 drop`, 12 W each) take 0.24 s at 12 and 24.9 s at 16 on the installed engine. Cause: U-TERMS pairs a shared quotation pair once per path (no repeat check, as PARAM-REPEAT? gives a param pair), and CALL-VAR?'s trail scan grows with those pairs. A repeat check is unsound on master's QUOT-PAIR-AS (a handed pair adds to the open kept pair's KEPT-RUN; facts moved by another pair between two equal pairs are judged only by the second); the flows feature replaces both with flows, where it holds once the loop edge's facts raise and the DUE entries are shown unchanged by a repeat. Acceptance: each program's check time grows linearly with the count of W; every answer unchanged. Depends: the flows feature ("Judge quotation facts along flows") on master. Claim: unassigned.
