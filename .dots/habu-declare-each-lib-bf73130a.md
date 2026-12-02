---
title: "Declare each library's error codes in its file"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:24:04.540468+01:00"
---

Problem: src/lib/error.f declares 253 codes for other libraries (C6000 simulator, Thumb assembler, type declarations), so every program carries ~32 KB of names and texts for codes it can never throw (/tmp/jerry-kai/eff-run-report.md finding 3). Acceptance: each library's codes are declared in that library's file; the empty program's size measured before/after. Depends: none. Claim: unassigned.
