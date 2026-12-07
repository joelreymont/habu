---
title: "Report a top-level throw in check.f's own format"
status: open
priority: 2
issue-type: task
created-at: "2026-10-31T21:33:20.739635+02:00"
---

Problem: tools/check.f runs a program's top-level code in its own process, so an engine exit there bypasses check.f's records. t84.f (`84 throw` at top level) makes check.f exit 84 with no output at all; a sealed reopen inside `evaluate` prints the engine's `E-SEALED-PACKAGE: ...` line instead of a check.f record, in prose and with --json-errors alike. Acceptance: every top-level throw or engine exit while check.f checks a subject becomes a check.f record (code, file, line, column, token; JSON with the same keys as other records) and check.f's own status; t84.f and the evaluate case are in a test. Files: tools/check-core.f (where top-level code runs). Depends: none. Related: habu-check-src-through-1198f4ed, habu-run-check-f-30bef6ec. Claim: unassigned.
