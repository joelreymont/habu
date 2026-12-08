---
title: Read the console on Windows
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T13:08:01.915774+01:00"
closed-at: "2026-12-08T10:02:41.194700+01:00"
close-reason: done on master
---

Problem: GENIO and LINE-EDITOR read the terminal through row ioctl, which the Windows kernel lacks, so no Windows program reads a console line with editing. Acceptance: LINE-EDITOR reads and edits a line in a Windows console as on Linux, and GENIO's terminal queries answer there. Depends: none. Claim: unassigned.
