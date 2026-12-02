---
title: "Kill a Windows pool's reaped children"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T14:27:02.851179+01:00"
---

Problem: process.f:1186 always requires process-reaper.f, which requires process-tree.f and spawns a helper with child fd 3 mapped (process-reaper.f:29, :66); on Windows that spawn answers EINVAL. Tender's corpus pool (src/corpus.f:504-505, :631) calls REAPER-START, REAPED and REAPER-STOP. Acceptance: on Windows REAPER-START, REAPED and REAPER-STOP keep their effects: a REAPED child and its tree end when the pool ends by any means, TerminateProcess included, and at REAPER-STOP; the pool's other children live on. Depends: none.
