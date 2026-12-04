---
title: Check past a disabled block
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T02:51:11.721452+01:00"
---

Problem: tools/check.f follows a top-level [if] only after target predicates (docs/forth-card.md section 2, 'The verifier follows a [if] only after target predicates'), so a test disabled with 'false [if] ... [then]' (test/file-objects.f:1013) stops the check there with W-CHECK-STOPPED, and nothing after it in the file, or in any file that loads it, is checked. Acceptance: check.f --verify-only follows a top-level [if] whose flag is the literal true or false as it follows a target predicate: test/file-objects.f checks to its end (rc 0, no W-CHECK-STOPPED). Depends: none. Claim: unassigned.
