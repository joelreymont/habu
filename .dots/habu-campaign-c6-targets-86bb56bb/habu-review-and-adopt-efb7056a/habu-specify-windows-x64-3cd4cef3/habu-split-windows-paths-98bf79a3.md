---
title: Split Windows paths at backslashes
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T16:02:54.113494+01:00"
closed-at: "2026-12-02T17:29:22.290659+01:00"
---

Problem: FS:BASENAME and JOIN-SEPARATED? split a path only at /, so a path given with \ is not split on Windows, where Win32 takes both. PREFIX-DIR (src/lib/fs-mutate.f) keeps only `/` whole, so `C:/` becomes `C:` and ATOMIC-WRITE-FILE of a file in a drive root opens the drive's current directory. Acceptance: on windows-x86-64 the path words split at / and \ as Win32 does; a drive root stays a root; Linux paths keep their meaning. Depends: none. Claim: unassigned.
