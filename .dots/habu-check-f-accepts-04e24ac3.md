---
title: check.f accepts a top-level 2drop of a str
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T21:59:07.999322+01:00"
---

Problem: a file holding only the line s" ab" 2drop (or s\" ab" 2drop) is rejected by --load, rc 70, E-LAYOUT-VALUE '2drop at top level would take part of a value held in more than one cell', while tools/check.f --verify-only on it answers rc 0 (master f1f3f277 engine, gen 2). check.f must reject what the load rejects. Acceptance: --verify-only rejects the file with the same code and text as --load; a test holds the case. Depends: none. Claim: unassigned.
