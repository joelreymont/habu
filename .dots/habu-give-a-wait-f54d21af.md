---
title: "Give a wait window poll(2)'s meaning"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-21T15:01:08.515428+01:00"
closed-at: "2026-12-21T15:40:00+01:00"
close-reason: "TIME:FOREVER is -1; TIME:DEADLINE gives a negative window MEM-MAX-N and 0 now; AIO, OS-FILE/OS-SOCKET POLL, TASK:SLEEP, curl, MCP and every window word follow; combine sites cap by deadlines; signal-test's -1 WAIT and capture-tree's -1 EOF-WITHIN wait, 0 cases kept"
---

Problem: Habu 25f86704 (jerry, 2026-12-07, never brought to Joel) made a window of 0 or less check once and TIME:FOREVER the largest window; C habit writes -1 for no end, which now silently checks once (sapd, kaid), and HTTPC's 0 changed from no limit to check once (Omabox). Joel 2026-12-21: "you can use -1 to wait forever and 0 to check and return immediately". Acceptance: a negative window waits without end, 0 checks once, a positive one waits that long, in every word that takes a window; TIME:FOREVER is -1; no place that combines a window with another turns a wait without end into a bounded one or the reverse; tests show -1 waits and 0 checks once. Depends: none. Claim: jerry, lane jb-forever.
