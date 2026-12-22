---
title: Assert how a halted curl transfer ended, not a clock
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T19:51:54.675155+01:00"
closed-at: "2026-12-22T19:53:52.801682+01:00"
---

Problem (curl RCA, 2026-12-22): src/lib/net/curl-test.f HALTED-PERFORM (~6007, CASE-HALTED-HANDSHAKE and the stall case) and LOOKUP-CHILD (~6120) assert took < HALT-END-MS (2 s) after TASK:HALT; the halted thread's busy time in curl_multi_perform and the poll (TRANSFER-POLL-MS, 1 s) make took grow without bound when the host starves it: reproduced 2 of 7 (2886, 3448 ms) under CPU starvation, master's curl.f included. test/AGENTS.md: a hang is named by its WAIT line, never ended by a clock. Acceptance: the halt cases assert how the task ended (result kind, PERFORM-RETURNED), set no transfer timeout that could end PERFORM instead of the halt, and assert no wall-clock bound. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-curlclock
