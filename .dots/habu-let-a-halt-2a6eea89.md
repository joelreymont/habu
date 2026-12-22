---
title: "Let a halt reach model.f's GATE waits"
status: active
priority: 2
issue-type: task
created-at: "2026-12-22T16:31:44.343312+01:00"
---

Problem (norbert, 2026-12-22): src/lib/net/model.f waits on each call's GATE with TASK:WAIT-SEM (~2755, 2764, 4121, 4131, 4140, 4433), which no TASK:HALT reaches; START-LOCKED (~2733) holds the gate across CURL:STREAM-START and CHECK-STATUS, which may wait on the network, so a task halted while waiting for the gate (END-TRANSFER, REQUIRE-GOING, END-CALL, HALT-CUT) waits on another task's transfer start. Acceptance: reproduced or shown bounded by reading; if it can be held long, the gate's waits serve a halt (the shared parked wait from bearer.f), with a test a halted waiter fails before and passes after. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-modelgate (assessment running).
