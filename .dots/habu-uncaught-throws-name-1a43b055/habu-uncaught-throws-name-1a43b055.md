---
title: Uncaught throws name the code and where it was thrown
status: open
priority: 2
issue-type: task
created-at: "2026-11-10T10:09:43.118439+02:00"
blocks:
  - habu-make-incremental-builds-41fd3214
---

Problem: an uncaught throw does not say where it was raised. With `: F ( n n -- ) < if E-A-EMPTY throw then ;  : G ( -- ) 1 2 F ;  G` the record is placed at the top-level `G`, never at the `throw` in F, and a built program whose MAIN calls G prints the code and its help with no place (THROWN-AT, src/habu/interpreter.f:3306; ERROR:OPEN, src/lib/error.f). Goal: an uncaught throw names the file and line of the `throw` that raised it, in a loaded file and in a built program on every target. Acceptance: both cases above name F's `throw`; `A B <cmp> if E-X throw then` also prints the two values compared; a failed `require` names each require on the way to it; `throw` stays ( n -- ) and no source changes; a path that does not throw costs nothing more; a warm build equals a cold one; docs/debugging.md says the places are what the task threw, not a call chain; each is a test. Depends: habu-make-incremental-builds-41fd3214. Claim: unassigned.
