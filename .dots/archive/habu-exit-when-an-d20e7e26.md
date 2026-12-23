---
title: Exit when an accept breaks instead of leaving a deaf server
status: closed
priority: 2
issue-type: task
created-at: "2026-12-23T09:52:29.648223+01:00"
closed-at: "2026-12-23T10:57:04.678104+01:00"
---

Problem: src/lib/net/http.f ACCEPT-FAILED's broken arm, a cancelled accept poll and a wake poll that ends call STOP-LISTENER, which logs and stops accepting on both sockets while the process lives, so every later client waits in the backlog until someone restarts it (the jb-fd500 worker, norbert's review of 2026-12-23); Joel 2026-12-22 for the descriptor bound: "you report error and exit, or drop connections". Acceptance: each such path reports an error line and ends the process (its unit restarts it), or the lead shows a path that recovers by itself; spec/HttpServe.tla already fails a deaf live listener: PendingTaken (:977-982) requires a pending connection be taken while the listener listens, Leave (:417-429) leaves only when the run stops or STOP halts it, and ArmFails (:240-245) only before START returns, so no transition models one; these paths end the process, which the spec leaves out; tests. Depends: none. Claim: agent=jerry-worker workspace=.jj-ws.noindex/jb-brokenexit.
