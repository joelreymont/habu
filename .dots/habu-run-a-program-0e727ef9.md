---
title: "Run a program word an engine word enters as the program's"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T17:22:51.402517+01:00"
---

Problem: in a check, RUN-STEP (src/habu/check-run.f) runs a step at OWN only when the step's own word is a program word, so in `' E execute` E runs with multi-error on: a rejection inside E returns and E's code runs on. `: E ( -- ) s" : BAD ( -- n ) 1 2 ;" evaluate-closed  begin again ;  ' E execute` hangs under --check where --load gives 70; `: L ( -- ) [: s" b.f" included ;] catch drop ;  ' L execute` (b.f rejected) gives --check 70, --load 0, and 0 when L is called directly. Acceptance: in a check, a rejection inside program code an engine word entered ends the run or is caught as in the load: the first program 70, the second 0, whichever way L or E is entered; both are cases in test/check-run-test.f. Depends: habu-stop-a-check-68f50c20. Claim: unassigned.
