---
title: Answer ENAMETOOLONG for an over-long name under a Windows link
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T15:08:12.992930+01:00"
---

Problem: on Windows a read of a 300-character name under a file-flagged symlink answers EACCES (13: the open fails with Windows code 5), where Linux answers ENAMETOOLONG (36) (wtE5 probe fl/<300>, src/lib/os-file/windows.f PATH-FAILED). Acceptance: the probe answers 36 on Windows as on Linux, in windows-test.f. Depends: none. Claim: unassigned.
