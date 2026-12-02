---
title: Give Windows programs local time
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:08:01.901598+01:00"
---

Problem: Habu's local time (src/lib/date-zone.f:1-3) reads the IANA database under /usr/share/zoneinfo, which Windows does not have, so dots' local time (dots/main.f:1054-1055) has no Habu word on Windows. Acceptance: a windows-x86-64 program converts an epoch to local time in a named zone (Europe/Zurich, America/New_York, across a DST change) with the same answers as on Linux. Depends: none. Claim: unassigned.
