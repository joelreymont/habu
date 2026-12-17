---
title: Reserve dynamic storage without a call when it fits
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T02:18:46.467902+01:00"
---

Problem: DYNAMIC-STORAGE:RESERVE (src/core/dynamic-storage.f) runs 4,480,274 times on the Zen load for about 95M instructions (0.67%, master 74ffea22, /tmp/jb-prof27/out), and 99.96% of calls find the capacity already there. Acceptance: a reserve that fits costs a few instructions at its caller or in a frameless path, exact; the 9351 programs identical; the Zen load's instructions lower. Depends: none.
