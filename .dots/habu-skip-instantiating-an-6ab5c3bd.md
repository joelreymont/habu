---
title: Skip instantiating an absent return row and scan blanks cheaply
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T03:32:02.080045+01:00"
---

Problem: on the Zen load (master 8877a2c2, /tmp/jb-prof28/out) 22.6% of E-INST-FROM's 2.16M calls get offset 0 and return 0 (EFF-APPLY's and CF-RECURSE-EFF's rin/rout for a record without a return row), and CHECK-SCAN-WALK calls TBLANK? 5.52M times for 66.2M instructions (src/core/checker.f, check-walk.f). Acceptance: an absent row costs no call, and a blank test costs a few inline instructions; the 9351 programs identical; the Zen load's instructions lower. Depends: none.
