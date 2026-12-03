---
title: Reject EXPORT outside a package in check.f
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:37:11.139670+01:00"
---

Problem: tools/check.f --verify-only answers rc 0 for a top-level 'EXPORT dup' with no package open, while loading rejects it with E-EXPORT-NO-PACKAGE (src/habu/interpreter.f EXPORT-NO-PACKAGE); src/habu/verify-source.f RECORD-EXPORT exits when no package is active. Acceptance: --verify-only rejects it with the loader's E-EXPORT-NO-PACKAGE record and rc 70; a load makes the rejection once. Depends: none. Claim: unassigned.
