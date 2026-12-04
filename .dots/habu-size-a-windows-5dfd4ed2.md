---
title: "Size a Windows task's path slots to the path"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T15:42:32.776754+01:00"
---

Problem: with Windows PATH-CAP at 98244 bytes (change oowxrouy), every task's user area holds the REJECTION, FS-PATH and OS-FILE path blocks at PATH-CAP (src/habu/layout.f:1080-1137, src/lib/rejection.f:110-113, src/lib/process.f:122 PATHZ-ROW), which map-anon commits with VirtualAlloc for every task (src/os/windows-x86-64/sys.f:152-155): 1,052,080 bytes per task instead of 83,040, so 1,000 connection tasks commit about 1 GiB. Acceptance: a Windows task's committed user area does not grow with PATH-CAP; each path buffer is sized to the path at hand. Depends: none. Claim: unassigned.
