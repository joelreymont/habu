---
title: Give one meaning to a negative wait window
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T21:05:47.343876+01:00"
---

Problem: a wait's window is the time left to its deadline: 0 or less checks once, only TIME:FOREVER waits without end, and of an operation's waits only the first may look at a passed deadline. Three lines of it have no test. Acceptance: these cases are tests: CURL:CONNECT-TIMEOUT! at 0 and at -1, a pg wait whose result is ready at its one look past the deadline, and an fd write with room at its first look past the deadline. Depends: none. Claim: unassigned.
