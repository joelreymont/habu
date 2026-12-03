---
title: "Start a poll's deadline when it is asked for"
status: active
priority: 2
issue-type: task
created-at: "2026-12-03T20:42:28.246290+01:00"
---

Problem: src/lib/aio.f POLL (:961) and TIMEOUT (:976) set their deadline in DEADLINE! (:619) after REC-CLAIM takes AIO-LOCK (:434), so a wait that stalls on the lock outlasts its ms by the stall; WAIT-READABLE (src/lib/net/http-request.f:162) can then run past a request's deadline. Acceptance: the deadline counts from the call; a test with AIO-LOCK held past a quiet POLL's ms sees it end idle, where today it waits the whole ms again. Depends: none. Claim: agent=phil workspace=.jj-ws.noindex/phil-aiodl.
