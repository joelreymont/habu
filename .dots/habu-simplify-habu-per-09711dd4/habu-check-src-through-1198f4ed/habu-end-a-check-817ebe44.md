---
title: End a check when its starter dies on macOS
status: open
priority: 2
issue-type: task
created-at: "2027-01-02T12:26:56.443143+01:00"
---

Problem: a check the language server started ends with the server on Linux (PR_SET_PDEATHSIG, src/habu/overlay.f ENDS-WITH-PARENT); on macOS and Windows that word is empty, so when the server is killed while the document's program loops, the check runs on for ever, one busy core each time. Acceptance: on both a check ends when its starter dies: on macOS by watching the starter's exit (EVFILT_PROC, NOTE_EXIT), on Windows by the job object's kill-on-close; a test on each that fails without it. Depends: a macOS host to run it on (none on 2027-01-02). Claim: unassigned.
