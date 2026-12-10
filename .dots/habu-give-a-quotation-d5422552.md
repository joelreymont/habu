---
title: "Charge a RECURSE only the throws its word makes"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:18:09.111621+01:00"
---

Problem: CF-RECURSE-EFF (src/core/checker.f, XEDGE-RECUR din 0 1 CALL-THROW-KEPT) charges every self-call a throw, whether or not its word can throw, so a RECURSE in a catch body is rejected E-STALE-READ where the same call to the finished word loads: `: V ( n -- n ) {: x:n :} x 0 > IF x [: 1 - RECURSE ;] catch drop ELSE x THEN ;` is E-STALE-READ, though V cannot throw. Acceptance: a self-call carries the throws its word has once the word is checked; V loads; a word that can throw still makes its catch's stale read E-STALE-READ (a catch-stale-suite case each way). Depends: none. Claim: unassigned.
