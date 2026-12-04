---
title: Retry a Windows folder rename another process holds
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T15:22:42.624168+01:00"
---

Problem: a folder rename on Windows answers ERROR_ACCESS_DENIED while any process holds a file inside it open; Defender (most likely) holds a just-written file for a few ms, so dot on Windows fails about 1 run in 125 at REOPEN-ARCHIVED's rename (dots main.f:2052-2057 -> src/lib/os-file/windows.f RENAME-HANDLE); the same rename 6-17 ms later always succeeds (hunt dpcR). Joel 2026-12-04 (interview): Habu's Windows folder rename retries access denied for up to 2 s, like Go. Acceptance: RENAME-HANDLE retries ERROR_ACCESS_DENIED on a folder with growing sleeps for up to 2 s; a test holds a file under a folder, releases it after a short wait and the rename succeeds, and a hold past 2 s answers EACCES; dpcR's dots loop on pulsar runs 1500 times with no failure. Depends: none. Claim: unassigned.
