---
title: Find why a tcp4 echo read never returns
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T10:40:52.994521+01:00"
---

Problem: under 30 concurrent copies of src/lib/net/tcp4-test.f (3838 runs), one run sat 217 s in poll(-1) in a single thread with a listener holding one connection never accepted and a client connected to it, which fits T-ECHO's blocking read after ECHO-TASK ended without accepting (tcp4-test.f:593-604, DATA-READY src/lib/net/tcp4.f:317); reproducer /tmp/jerry-kai/tcp/scripts/loop2.sh. Acceptance: the cause named with evidence and fixed at its layer; no hang in a run of the reproducer as long as the one that hung. Depends: none. Claim: unassigned.
