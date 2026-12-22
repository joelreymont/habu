---
title: "Release a model call's gate when its section throws"
status: active
priority: 2
issue-type: task
created-at: "2026-12-22T18:01:18.162954+01:00"
---

Problem: src/lib/net/model.f BEGIN-AGAIN (~6390) takes the call's GATE, then runs BEGIN-EVENT, whose OUTCOME! (~817) allocates and can throw, before TASK:SIGNAL-SEM; a throw leaves the gate taken and every later waiter on that call's gate (END-CALL, REQUIRE-GOING, HALT-CUT, END-TRANSFER) waits forever. Acceptance: the gate is released on every exit; a test with an allocation failure in OUTCOME! shows a later gated word on that call ending. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-gatethrow.
