---
title: Join a catch cell that changes only its own vars
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T09:16:08.456776+01:00"
---

Problem: a reshaping catch leaves stale a cell whose per-cell meet changes only variables the catch's own instance minted, so an intact untyped-variable address is rejected: with error.f, option.f, `variable CS-TICK  variable CS-TICK2`, `: M4 ( n n ^n -- n ) [: CS-TICK @ 0= if 7 throw then drop drop drop 5 OPTION:SOME CS-TICK ;] catch drop @ nip ;` is rejected E-STALE-READ at @, while the same body with `: TICK ( -- ^n ) CS-TICK ;` in place of CS-TICK loads and runs right. Cause: ROW-STALE-FROM takes its floor at the trial, so every instance variable counts as older. Acceptance: M4 loads and reads each path's own cell; a meet that changes a variable older than the instance, or an instance variable an older one reaches, still leaves the cell stale; catch-stale, xt-effect-test and checker-soundness-suite pass. Depends: none. Claim: unassigned.
