---
title: "Judge a loader word past a skipped arm as the load does"
status: open
priority: 2
issue-type: task
created-at: "2026-11-15T23:46:57.258718+01:00"
---

Problem: with a loadable v-ok.f beside it,

    HB-TARGET-WASM? [if] : require ( -- ) ;
    [then]
    require v-ok.f

loads on a native host, rc 0, because the arm is skipped. tools/check.f, in every mode, is E-LOADER-FORM at 3:1.

Cause: the check's walk records the names that a skipped arm defines (src/habu/verify-source.f, `WALK-NAMES` :4555 and `SKIP-ARM` :4593). test/diag-position-test.f:3324 (`TEST-LOADER-ARM`) pins the rejection.

Acceptance: every check mode passes the program, and rejects it as the load does when the arm is taken; `TEST-LOADER-ARM` pins both.

Depends: none. Claim: unassigned.
