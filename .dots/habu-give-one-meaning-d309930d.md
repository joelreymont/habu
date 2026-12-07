---
title: Give one meaning to a negative wait window
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T21:05:47.343876+01:00"
---

Problem: a wait's window is the time left to its deadline: 0 or less checks once, only TIME:FOREVER waits without end, and of an operation's waits only the first may look at a passed deadline. Chrome's loops do not follow the last part: READY? (src/lib/browser/chrome.f), under SEND's and EVENT's loops, and CLOSE's DRAIN poll once more at a passed deadline on every round, so a Chrome that keeps writing events holds them past their limit (a SEND limited to 200 ms ended after 311 to 1109 ms). Acceptance: SEND, EVENT and CLOSE end at their limit whatever Chrome writes, shown with a fake peer that always has an event ready; these cases are tests: CURL:CONNECT-TIMEOUT! at 0 and at -1, a pg wait whose result is ready at its one look past the deadline, and an fd write with room at its first look past the deadline. Depends: none. Claim: unassigned.
