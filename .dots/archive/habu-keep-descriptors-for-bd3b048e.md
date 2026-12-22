---
title: Answer 500 and log at the descriptor bound
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T19:02:40.301688+01:00"
closed-at: "2026-12-22T21:23:23.079973+01:00"
---

Problem: at the descriptor bound HTTP's listener either leaves a client waiting in the kernel's backlog (ACCEPT-FAILED's `starved` pause, src/lib/net/http.f:867, REPORT-STARVED :789) or, when the connection's task cannot make its queue (SERVE-CONNECTION :678, TASK:QUEUE), closes the client unanswered (REPORT-FAILED :668), a reset. Seen in Maki at 964 views under a limit of 3,000.
Joel 2026-12-22: "when you run out of file descriptors, you report error and exit, or drop connections"; "you report a fucking error and drop the connection with some 500 error, and log that, which gives humans opportunity to investigate"; "i gave no instruction for waiting for descriptors to be available". Interview, chosen option: "Spare fd, 500, log: Keep one spare descriptor; close it to accept, answer 500, close, log an error."
Acceptance: at the bound no client waits for descriptors and none is closed unanswered: an accept that fails for want of descriptors gives up the listener's spare, accepts, answers 500, drops the connection and keeps a spare again; a connection whose task or queue cannot be made answers 500 and closes; each logs an error line; nothing counts free descriptors. When no descriptor is left to answer with (the spare not opened again, or the accept failing again once the spare is given up, as when another task's open takes the slot), the process logs an error line and exits with EXIT-STATUS:SYSTEM, which drops every connection, and its unit starts it again: checked on prod1 2026-12-23, tender.service, zen.service and maki.service Restart=always RestartSec=5s, maki-native-demo.service Restart=on-failure. spec/HttpServe.tla models both paths and TLC passes (through norbert).
Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-fd500.
