---
title: "Tell a top-level step's cells past its copies"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T11:05:35.906941+01:00"
---

Problem: STEP-TELL (src/core/check-walk.f) works out the cells a top-level step took and left by meeting its rows, so after a fact-only copy (WIN-STEP's or a cut's ROW-CUT-PROOF) every cell counts; under hb --check, VERDICT (src/habu/check-run.f) then answers UNKNOWN from a cell below the call's inputs and STAND-IN (src/habu/interpreter.f) replaces every cell. Shown on master by `hb --check` of: `: R0 ( -- n ) 1 2 ; require src/lib/fs.f` / `: NOP ( -- ) ;` / `: N ( -- n ) s" <scratch>/x" s" a" FS:WRITE-ALL 3 ;` / `: MK-UNDER ( R n [ R -- R ] -- R n ) swap >r execute r> create ;` / `N 1 ' NOP MK-UNDER FOO`: it stops at MK-UNDER because it takes a value that is not known (N's cell below its inputs), where the cause is the earlier word that did not run. Acceptance: STEP-ASK and STEP-TELL take the counts from the call record (CALL-COUNTS and CALL-COUNTS! in src/core/checker.f), with that program as a check-run test that fails on master; every difference among the 9351 programs shown to be the fix; the Zen load no slower. Depends: none.
