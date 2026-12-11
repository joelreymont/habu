---
title: "Stop httpc-test's AWAIT-INPUT polling a failed send for ever"
status: active
priority: 2
issue-type: task
created-at: "2026-12-11T00:36:48.886373+01:00"
---

Problem: src/lib/net/httpc-test.f TEST-HTTPS-WOKEN sets its 100 ms stall (DEADLINES!) before its first SEND, so the stall also bounds the TLS handshake, and the case fails at once when the peer's handshake is slow (19 of 21 runs with s_server at nice 19 on loaded cores, /tmp/stuart/httpc-send/loop.sh). Acceptance: src/lib/net/httpc.f's contract says a stall set between SEND and NEXT bounds the waits after it; the case sets its short stall after SEND; the httpc suite passes alone and under that load. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/httpc-stall.
