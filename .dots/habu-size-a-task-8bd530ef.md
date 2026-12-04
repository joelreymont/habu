---
title: "Size a task's path buffers by its paths"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T16:27:53.604284+01:00"
---

Problem: on windows-x86-64 PATH-CAP is 32766*3 bytes, and REJECTION's FILE/LABEL/LABEL-NAME/LAST texts (src/core/rejection.f:110-113), FS-PATH-ABI's four buffers and OS-FILE-ABI's WIDE-A/WIDE-B (src/habu/layout.f:1082-1135) and src/os/windows-x86-64/rows.f's path frame are sized by it, so every Windows task commits about 1 MB (83 KB before). Acceptance: a task's user area is the same size with PATH-CAP at 777 and at Windows' limit, and a Windows task's commit charge does not move with PATH-CAP. Depends: none. Claim: unassigned.
