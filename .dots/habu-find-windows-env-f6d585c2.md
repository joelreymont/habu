---
title: Find Windows environment names in any case
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T14:42:13.486644+01:00"
---

Problem: src/os/env-base.f ENV=? compares a variable's name byte for byte, while Windows treats names without regard to case and stores the search path as Path, so a windows-x86-64 program's s" PATH" GETENV answers empty; the first reader affected is src/lib/process-env.f:438. Acceptance: on Windows a lookup finds a variable whatever the case of its name, as Windows' own lookup does; Linux lookups keep their bytes. Depends: Give a Windows program its arguments (e2e73490). Claim: unassigned.
