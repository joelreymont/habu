---
title: Let no net test fail from a slow host
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T01:16:43.901615+01:00"
---

Problem: these cases fail on a right library when a task waits a second for a CPU, as it does on a host at a load of 200. src/lib/net/curl-test.f: TEST-UDP-SOCKET wants a request out within 1 s, TEST-OS-ERRNO a connection within 100 ms, DRIBBLE-LOW-SPEED a server task never idle for 1 s, STALL-CONNECT-TIMEOUT a connection within 1 s, CASE-STREAM-TIMEOUT-RESTART a full stream and a second fetch within 1 s each. CASE-HALTED-VECTOR wants its waiter halted before the server ends a 192 ms trickle. src/lib/pg-pool-test.f IDLE-KEPT-CASES lends again within 500 ms. src/lib/net/model-test.f gives its server an idle limit of 1000 ms. Acceptance: no delay of any task can fail them, and each still fails or waits at its printed label when the library is broken. Depends: none. Claim: unassigned.
