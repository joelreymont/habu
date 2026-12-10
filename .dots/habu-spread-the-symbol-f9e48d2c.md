---
title: Spread the symbol index hash
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T19:58:19.998164+01:00"
---

Problem: src/core/checker.f HIDX-HASH masks FNV's low bits, whose multiply carries only upward, the weakness E-NODE-HASH had. Acceptance: on the Zen load the symbol index's occupied buckets and longest chain match an even hash's. Depends: none. Claim: unassigned.
