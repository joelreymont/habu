---
title: Never reset a connection accepted at the descriptor bound
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T20:41:43.121632+01:00"
---

Problem: the HTTP listener counts free descriptors (ROOM?, src/lib/net/http.f in lane jb-fdbound) on its own thread, but a connection's queue is made later on the connection's task (SERVE-CONNECTION, TASK:QUEUE); a handler's file open between the two takes the descriptors, QUEUE-MAKE throws, and the accepted client is closed unread, a reset. At the bound with handlers that open files (Maki's case) every resume opens this window. Found by the review of the descriptor hold (2026-12-22). Acceptance: no connection the listener accepts is closed for want of descriptors, whatever other tasks open; spec/HttpServe.tla models it and TLC passes (through norbert). Depends: habu-keep-descriptors-for-bd3b048e landing. Claim: unassigned.
