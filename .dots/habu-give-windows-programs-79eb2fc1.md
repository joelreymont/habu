---
title: Give Windows programs a temporary directory
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T14:42:13.502746+01:00"
---

Problem: TMP-PATH (src/os/env-base.f:111) and its twins (src/lib/fs-mutate.f:1194, src/lib/test/runner.f:372) fall back to /tmp and join with /, which names no directory on Windows, where the temporary directory is TEMP/TMP or GetTempPathW. Acceptance: a windows-x86-64 program's temporary paths name a writable directory on Windows. Depends: habu-give-windows-programs-c3c234e7. Claim: unassigned.
