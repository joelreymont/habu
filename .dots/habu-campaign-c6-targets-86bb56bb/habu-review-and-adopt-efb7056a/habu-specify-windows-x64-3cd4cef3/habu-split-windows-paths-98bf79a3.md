---
title: Split Windows paths at backslashes
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T16:02:54.113494+01:00"
---

Problem: FS:BASENAME and JOIN-SEPARATED? split a path only at /, so a path given with \ is not split on Windows, where Win32 takes both. Acceptance: on windows-x86-64 the path words split at / and \ as Win32 does; Linux paths keep their meaning. Depends: habu-give-windows-programs-c3c234e7. Claim: unassigned.
