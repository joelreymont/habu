---
title: "Kill a Windows pool's reaped children"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T14:27:02.851179+01:00"
---

Problem: OS-PROCESS's Windows reaper (NEW-REAPER, END-REAPER, a REAPED child's PGROUP holding the job) has run on Windows only at OS-PROCESS; REAPER-START, REAPED and REAPER-STOP have not, because PROCESS does not load on Windows until fs.f does. Tender's corpus pool (src/corpus.f:504-505, :631) calls them. Acceptance: on Windows REAPER-START, REAPED and REAPER-STOP keep their effects: a REAPED child and its tree end when the pool ends by any means, TerminateProcess included, and at REAPER-STOP; the pool's other children live on. Depends: habu-give-windows-programs-c3c234e7.
