---
title: "Test tools/check.f on an FSM:DEFINE machine"
status: open
priority: 2
issue-type: task
created-at: "2026-11-11T14:18:07.229235+02:00"
---

Problem: no test runs tools/check.f on a call to an FSM:DEFINE machine, which the check once stopped on and the load did not. It passes today: `require src/lib/fsm.f  using FSM  ENUM sst sa sb ;ENUM  ENUM sin go ;ENUM  : SENSE1 ( n -- sin ) drop construct sin go ;`, then on lines of their own `DEFINE M1 ( n ) sst sin`, `IN sa SENSE1`, ` go - >sb`, `FINAL sb -`, `;DEFINE`, then `;using  : RUN1 ( n -- ) construct sst sa M1 ;`. The cause of the old stop was never named, so nothing would show its return. Acceptance: src/lib/fsm-test.f runs tools/check.f on this program, which passes, and on one whose RUN1 calls M1 with a wrong effect, which is rejected with the load's code and token. Depends: none. Claim: unassigned.
