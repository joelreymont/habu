---
title: Defer an uncertain EXPORT in check.f
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:57:46.592286+01:00"
---

Problem: src/habu/verify-source.f RECORD-EXPORT exits silently when rendered text may have opened a package, where PACKAGE-KEYWORD-GUARD reports a DW-RENDERED deferral for public and ;package: check.f passes such an EXPORT with no warning. Acceptance: check.f --verify-only reports W-CHECK-DEFERRED for an EXPORT whose package state it cannot see, as it does for public; a require-check case fails without the change. Depends: none. Claim: unassigned.
