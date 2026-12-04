---
title: Check a contract quotation wherever it meets another
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T21:11:23.405777+01:00"
---

Problem: a word that installs its quotation parameter under a defer's contract is checked only at a direct call (CONTRACT-ARGS in EFF-APPLY). [: drop 5 ;] ['] LIN-INSTALLN execute loads (rc 0) and a defer ( c -- c ) is then called at any type with a quotation that returns 5; a higher-order word that hands its quotation to such an installer through an execution token is untested. Acceptance: every path that hands a quotation to a parameter kept under a contract (direct call, execute, a higher-order word, in any argument order) rejects one narrower than the contract with E-CALLABLE-NARROW, and a quotation as general as the contract loads. Depends: habu-check-a-kept-925664da. Claim: unassigned.
