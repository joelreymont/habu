---
title: "Reject a build when hb's data leaves no build space"
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T08:24:15.175674+01:00"
---

Problem: src/habu/linker.f MAP opens the build space between hb's DP (rounded up) and its DP ceiling; when DP comes within one mapping page of the ceiling the span is zero or negative and RENEW fails into REJECTION:MAP-PASS with a non-positive size, an unclear message. Acceptance: such a build is rejected with a message naming hb's data and its ceiling, by a test or by reading if no test can reach it. Depends: none. Claim: unassigned.
