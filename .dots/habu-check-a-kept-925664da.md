---
title: Check a kept quotation parameter at its call
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T20:46:43.796872+01:00"
---

Problem: a word that installs its quotation parameter with is (or stores it in a typed cell whose type is generic) passes QCON-OK? because the defer's fresh contract vars bind to the word's own var, which each caller then instantiates freely: defer DD ( c c -- c c ) : INSTALL ( [ c c -- c c ] -- ) is DD ; : GO [: drop dup ;] INSTALL ; erases a linear token twice, and [: drop 5 ;] into ( c -- c ) forges one (src/core/checker.f IS-APPLY, QCON-OK?). Acceptance: each such call is rejected with E-CALLABLE-NARROW at the caller's call; a generic installer called with a quotation as general as its contract loads and runs; a word that only runs its quotation parameter is unchanged; a test holds each. Depends: none. Claim: unassigned.
