---
title: Give one meaning to a negative wait window
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T21:05:47.343876+01:00"
---

Problem: a wait's ms window means a different thing in each library. A negative window waits without end in PROCESS POLL, POLL-IN and POLL-RESTART, SIGNAL:WAIT, AIO and OS-FILE:POLL; it is rejected by PROCESS WAIT-BOUNDED and CAPTURE-DEADLINE!, TASK (E-TASK-SLEEP-MS) and pg (E-BOUND); it is now in PROCESS:DEADLINE-AT, CHROME and FD:READABLE-WITHIN. 0 checks once everywhere except PG:CANCEL, PG:DEADLINE!, MCP and CURL:TIMEOUT!, where it means no bound, so callers add `1 max`. A computed window that goes negative when a caller runs late hangs where negative means without end. Ruling: a window is the time left to its deadline. A window of 0 or less has passed: the wait checks once and does not block. Only a window whose deadline no cell holds (TIME:FOREVER, which replaces PROCESS:WAIT-FOREVER so every waiting library can load it) waits without end; no wait rejects a window. Acceptance: PROCESS (POLL, POLL-IN, POLL-RESTART, WAIT-BOUNDED, CAPTURE-DEADLINE!), SIGNAL:WAIT, CHROME, FD, OS-FILE:POLL, OS-SOCKET:POLL, AIO, TASK (SLEEP, WAIT-MS, SLEEP-DEADLINE-AT), pg (DEADLINE!, CANCEL, NOTIFIED?), MCP and CURL follow the ruling; TIME:FOREVER exists and PROCESS:WAIT-FOREVER does not; every Habu caller that passes a negative window for no end passes TIME:FOREVER; a test per library shows a negative window and 0 each check once and TIME:FOREVER waits. Depends: none. Claim: unassigned.
