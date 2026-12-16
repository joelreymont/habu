---
title: "Check a record's facts are read without a walk"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T20:51:17.038371+01:00"
---

Problem: READ-BOUND (src/core/check-walk.f near :4602-4614), reached through FACTS-READ-XT from LIVE-BIND and seven other callers, costs about 180 instructions a bind to find a record's facts already read: 263,493 calls, 800 real reads, about 0.32% of the Zen load (master d668a98a; /tmp/jb-prof26/out2). Acceptance: an already-read record answers in a few instructions; the 9351 programs identical; the Zen load's instructions lower. Depends: none.
