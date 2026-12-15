---
title: "Verify a TRUSTED: body's lexical refusals"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T20:41:27.801199+01:00"
blocks:
  - habu-refuse-a-char-2c22c27b
---

Problem: the checker writes no record for a TRUSTED: body (src/core/check-walk.f, BWIN-UNJUDGED), so --verify-only, tools/check.f --all-errors and the LSP pass a TRUSTED: body that --load refuses: an out-of-range literal (TRUSTED: P-R ( -- n ) 99999999999999999999999 ;) passes --verify-only rc 0, and a char operand of more than one byte likewise. A builder or editor that checks with them learns of the error only at the load. Found reviewing the char operand fix. Acceptance: every refusal --load gives a TRUSTED: body's tokens is given by --verify-only, --all-errors and the LSP too, its stack effect still unjudged; tests for the literal and the char operand under each mode. Depends: habu-refuse-a-char-2c22c27b. Claim: unassigned.
