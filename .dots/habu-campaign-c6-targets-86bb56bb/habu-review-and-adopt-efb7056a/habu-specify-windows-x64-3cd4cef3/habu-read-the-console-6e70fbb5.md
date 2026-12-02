---
title: Read the console on Windows
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:08:01.915774+01:00"
---

Problem: GENIO and LINE-EDITOR read the terminal through row ioctl, which the Windows kernel lacks, so no Windows program reads a console line with editing. Acceptance: LINE-EDITOR reads and edits a line in a Windows console as on Linux, and GENIO's terminal queries answer there. Depends: none. Claim: unassigned.
