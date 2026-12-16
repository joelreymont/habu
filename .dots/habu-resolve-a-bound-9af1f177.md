---
title: Resolve a bound term once per bind
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T00:47:22.734043+01:00"
---

Problem: U-BIND (src/core/checker.f) calls T-RES on the same term up to five times per bind; on the Zen load 47% of T-RES's 18.05M calls repeat the previous call's argument (T-RES 205M instructions, 1.4%; master 74ffea22, /tmp/jb-prof27/out). Acceptance: U-BIND and the words it calls in one bind resolve each term once and pass it; the 9351 programs identical; the Zen load's instructions lower. Depends: none.
