---
title: "Name an unmapped address's error on Windows"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T13:04:52.343211+01:00"
---

Problem: src/lib/os-file/windows.f WIN>ERRNO (~178-200) maps every Windows code it does not list to EIO, so FlushViewOfFile of an unmapped address (WRITE-BACK, MSYNC) answers EIO where POSIX msync answers ENOMEM; the raw code is likely ERROR_INVALID_ADDRESS (487), not captured. Acceptance: the raw code captured on pulsar; WIN>ERRNO maps it to ENOMEM; windows-test.f's WRITE-BACK case compares OS-FILE:ENOMEM, not 5. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-winerrno.
