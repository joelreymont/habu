---
title: "Stop httpc-test's AWAIT-INPUT polling a failed send for ever"
status: active
priority: 2
issue-type: task
created-at: "2026-12-11T00:36:48.886373+01:00"
---

Problem: src/lib/net/httpc-test.f AWAIT-INPUT polls the connection's descriptor with timeout -1 and never checks that SEND succeeded; when SEND fails the descriptor is -1, which poll ignores, so the case blocks for ever (seen in TEST-HTTPS-WOKEN under load about 200, 2026-12-11, full suite; httpc passes alone). Acceptance: a failed send fails the case at once with what failed, and the case's wait on input is a WAIT line on a live descriptor; the httpc suite passes alone and under the load that hung it. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/httpc-send.
