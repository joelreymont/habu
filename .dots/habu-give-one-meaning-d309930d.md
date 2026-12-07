---
title: Give one meaning to a negative wait window
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T21:05:47.343876+01:00"
---

Problem: a negative ms means a different thing in each wait: PROCESS:DEADLINE-AT (src/lib/process.f:340) waits not at all, AIO DEADLINE (src/lib/aio.f:593) and OS-FILE:POLL on Windows (src/lib/os-file/windows.f:2381) never end, TASK SLEEP-DEADLINE-AT (src/lib/task.f:1646) rejects it with E-TASK-SLEEP-MS, and pg's bounds (src/lib/pg.f:1448-1456) reject it with E-BOUND while 0 means no deadline. A caller moving between them gets another wait than it wrote. Acceptance: after a census of every caller that passes a negative or zero window, each of these waits gives a negative window one meaning and 0 one meaning, and a test per library shows it. Depends: none. Claim: unassigned.
