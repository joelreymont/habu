---
title: Answer a repeated name lookup from the last one
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T19:18:05.290031+01:00"
---

Problem: LIVE-BIND (src/core/checker.f) makes 268,516 real lookups on the Zen load at about 1,794 instructions each (3.2%; master d668a98a); 121,277 (45.2%) repeat the same name in the same scope and checker state with the same result. Acceptance: a lookup whose name and state equal an earlier one's answers without the walk, exact (the 9351 programs identical), the Zen load's instructions lower. Depends: habu-keep-the-open-feee8b49 (its package context is the same lookup's input).
