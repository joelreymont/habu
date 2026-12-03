---
title: "Measure joined paths with FS:JOIN-LEN only"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T17:13:12.084141+01:00"
---

Problem: the length FS:JOIN-PATH writes is measured by private copies of fs.f's JOIN-LEN in src/lib/secret/dir.f:87 and src/lib/fs-mutate.f:1002, so the separator rule lives in several places. Acceptance: both call FS:JOIN-LEN (made public by the Windows executable search lane) and no other copy of the measure is left. Depends: the Windows executable search landing. Claim: unassigned.
