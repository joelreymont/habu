---
title: "Test a second does> after a made word in the head"
status: open
priority: 3
issue-type: task
created-at: "2026-11-10T19:13:08.233421+02:00"
---

Problem: no test holds the JSON record and place of a second `does>` in a checked definer whose head calls a made word. `: MK ( -- ) create ;`, `parses: MK 1`, `MK MADE`, `: MYK ( n -- ) MADE drop create , does> ( -- ) create does> ( -- ) ;`, one to a line, is E-DOES-TWICE at the second `does>` (line 4, column 55) in the load and the check. test/diag-position-test.f:4763 holds only the TRUSTED: form, and test/require-check.f:888 a plain definer in prose.

Acceptance: test/diag-position-test.f holds this program's code, token, line, column and bytes, in the load and the check.

Depends: none. Claim: unassigned.
