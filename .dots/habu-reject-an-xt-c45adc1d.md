---
title: Reject an xt stored into a typed hook cell under --verify-only
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T12:33:49.174749+01:00"
---

Problem: with `TYPED-VARIABLE HK [ -- parses creates renders ]`, `' ARENA HK !` passes tools/check.f --verify-only (rc 0), while the build, --load and check.f reject it with E-MISMATCH (the stack holds xt): the verify-only path checks the store differently from the others. Acceptance: --verify-only rejects it with the same E-MISMATCH text as check.f, and a test holds the case. Depends: none. Claim: unassigned.
