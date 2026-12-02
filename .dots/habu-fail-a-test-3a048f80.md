---
title: Fail a test row whose asserts failed
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T02:35:00.192495+01:00"
---

Problem: a test file whose run never calls T-REPORT passes the suite with failing assertions: src/lib/test/assert.f counts a failure in T-FAIL# and prints a TFAIL record, but only T-REPORT turns it into a failing exit status, and the suite judges a row by its exit status. src/lib/fmath-basis-test.f had no T-REPORT, so its failures printed and the row passed (seen under a mutant of src/lib/fmath-basis.f:317). Acceptance: a row whose process recorded a failed assertion fails whatever the file calls at its end; a file with no assertion failure is unaffected; the suite passes. Depends: none.
