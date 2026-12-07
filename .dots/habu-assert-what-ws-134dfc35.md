---
title: "Assert what ws-test's stops did, not their wall time"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:23:14.137785+01:00"
---

Problem: src/lib/net/ws-test.f asserts WS:STOP returned within IDLE-STOP-MS (:1929, :1954; and STOP-BOUND-MS + GRACE-MS at :1899) to show it had no socket to wait for; a loaded host overran it (assert 1270 'WS:STOP had no socket to wait for', capture /tmp/jerry-kai/stall/habu-red-pcqkg6cp). Acceptance: each case asserts what the stop did (which sockets it waited for, ended or killed) from state the test can read, never an upper bound on wall time, and passes with the test process stopped for seconds mid-case. Depends: none. Claim: unassigned.
