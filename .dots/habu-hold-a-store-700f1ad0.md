---
title: Hold a store gate with one finally
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T02:52:42.407227+01:00"
---

Problem: src/lib/db.f GATE-HELD nests a second finally so DEFER-LEAVE runs when TASK:RELEASE throws, and UNPIN's and SETTLE-SHADOW's comments name a gate's E-TASK-THREAD; both exist only because task.f GET/RELEASE throw on an OS mutex failure (sent to jerry: /tmp/carl-forjerry/task-get-die.md). Once GET and RELEASE end the process instead, GATE-HELD holds with one finally (RELEASE then DEFER-LEAVE) and those comments drop the gate's throw. Acceptance: GATE-HELD has one finally; comments true; db tests pass. Depends: task.f GET/RELEASE ending the process on an OS failure (jerry). Claim: carl.
