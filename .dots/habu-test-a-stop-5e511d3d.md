---
title: "Test a stop's kill count without racing its grace"
status: active
priority: 2
issue-type: task
created-at: "2026-12-07T16:57:24.207480+01:00"
---

Problem: src/lib/net/http-test.f HELD-WITH-PEERS-CASE ('a stop with a held handler and idle peers ends within its bound') stops a server with a 300 ms grace (SHORT-GRACE) and expects one task killed, the held handler; on a loaded host a peer's task that would end by itself has not run within the grace and is killed too (KILLED-TASKS 3 and 2 where 1 is expected, lane httpbody 2026-12-07), so a suite run before an install can fail with nothing wrong. Acceptance: the cases that wait out SHORT-GRACE pass however late a task runs, shown by stopping the process by PID at the stop; a server that kills a peer's task which would end by itself, or never kills the handler, still fails them. Depends: none. Claim: agent=phil workspace=.jj-ws.noindex/phil-heldpeers
