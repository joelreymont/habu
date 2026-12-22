---
title: Find why a curl transfer past its connect bound fails under load
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T19:51:54.689177+01:00"
closed-at: "2026-12-22T20:19:36.725107+01:00"
---

Problem (curl RCA, 2026-12-22): src/lib/net/curl-test.f STALL-CONNECT-TIMEOUT ('a transfer longer than the connect bound finishes whole', assert ~4356, CONNECT-BOUND-MS 100 at ~4328) failed asserts 651-653 (rc 2 not 0, status 0 not 200, empty body) in 2 of 49 runs under CPU load. Acceptance: its cause found and fixed at the cause; the case passes under the RCA's starvation setup. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-curlconn
