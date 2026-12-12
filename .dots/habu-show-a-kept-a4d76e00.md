---
title: "Show a kept quotation's whole type in found"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T02:52:45.128503+01:00"
---

Problem: a keep rejection's found: line prints the quotation's own facts rather than its full type, so expected: and found: can print identically (master, d23/q00779 in the 9351 checker programs, /tmp/jb-hold/dumps). Acceptance: found: shows what differs from expected in every keep rejection; a test in test/diag-position-test.f; every verdict unchanged on the 9351 programs, message differences shown true. Depends: none.
