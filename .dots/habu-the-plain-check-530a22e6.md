---
title: The plain check names another token than the load after a pinned failure
status: open
priority: 3
issue-type: task
created-at: "2026-11-10T14:30:27.294885+02:00"
---

Problem: when a body has a type error and, after it, an unknown word, the load and the check name different tokens. `s" : MADE ( -- ) ;" evaluate  : X13 ( -- ) 1 IF THEN MADEX ;` and `: D ( -- ) create does> ( -- ) 1 IF THEN MADEX ;` are E-UNDEFINED at MADEX in the load, and E-MISMATCH at IF under tools/check.f, with and without --verify-only. REJECTION-STEP (src/core/checker.f:26061) lets a compile rejection take the place of an earlier failure; the check keeps the first. Acceptance: one rule decides which token a definition's rejection names, the same in the load and in every mode of the check; both programs are cases of test/diag-position-test.f in each mode that remains. Depends: habu-check-src-through-1198f4ed. Claim: unassigned.
