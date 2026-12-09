---
title: Run the lock tests that spawn on Windows
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T01:03:37.388304+01:00"
---

Problem: BUSY-AND-CLOSE and WAIT-BLOCKS in src/lib/fs-lock-test.f are off on Windows because they forked; they now spawn src/lib/fs-lock-fixture.f, so nothing they call is missing there. Acceptance: both run on Windows and pass. Depends: none. Claim: unassigned.
