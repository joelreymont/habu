---
title: Split a looked-up token once
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T20:51:17.055146+01:00"
---

Problem: LIVE-BIND (src/core/checker.f) splits the same token about four times per lookup: CHECKER-QUALIFIED? runs 1,079,673 times for 268,516 lookups, and HEAD-RECORD (about 471 instructions) 95,829 times for about 27,000 qualified lookups, about 0.3-0.45% of the Zen load (master d668a98a; /tmp/jb-prof26/out2). Acceptance: a lookup splits its token and resolves a qualified head once; the 9351 programs identical; the Zen load's instructions lower. Depends: none.
