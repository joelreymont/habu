---
title: Read a remembered record symbol in fewer instructions
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T20:51:17.068509+01:00"
---

Problem: RSYM@ (src/core/checker.f, since e13693d4) costs about 90 instructions a call over 255,034 calls, about 0.15% of the Zen load (master d668a98a; /tmp/jb-prof26/out2), for a table read and an occurrence compare. Acceptance: the read costs a small fixed number of instructions; the 9351 programs identical; the Zen load's instructions lower. Depends: none.
