---
title: Scan to a byte with one word in the body walk
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T08:08:05.100920+01:00"
---

Problem: once the body-walk change ywrnpnmp lands, CHECK-SCAN-WALK (src/core/check-walk.f) moves TI to the first byte of a value or to TBLEN in two styles: the paren scan over a pointer and the `\\` comment scan through TBYTE=? (src/core/checker.f near :34558), its last caller (review of ywrnpnmp). Acceptance: one private CHECK word moves TI to the first byte c or TBLEN over a pointer, both scans call it, TBYTE=? and its comment are deleted; the 9351 programs identical. Depends: ywrnpnmp landed.
