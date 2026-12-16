---
title: "Keep a top-level step's rows instead of rebuilding them"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T14:12:19.845311+01:00"
---

Problem: CHECKER-TOP-SAVE (src/core/check-walk.f near :3835) copies DCUR and RCUR after every top-level step and CHECKER-TOP-LOAD re-instantiates them before the next (2.0% inclusive together, 74,780 top-level steps) (Zen load profile on master d1220161, /tmp/jb-zenprof). Acceptance: a design (read code, measure the share first) under which a top-level step's rows carry over without a copy and re-instantiation when nothing requires it; the 9351 programs identical; the Zen load's instructions lower and cycles no higher. Depends: none.
