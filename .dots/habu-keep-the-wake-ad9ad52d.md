---
title: "Keep the wake a SERVE's own wait took"
status: active
priority: 2
issue-type: task
created-at: "2026-11-30T00:07:48.987897+01:00"
---

Problem: model.f's caller rule (src/lib/net/model.f:58-65) lets a task TASK:WAIT after a round in which every SERVE answered false, but a SERVE that answers false can still run a consumer callback that waits: ACCOUNT's recorder and journal put before a tier resend (RECEIVE-ONCE), a resend's JOURNAL-GET? in LOOK-UP. TASK:WAIT takes one hint whoever posted it (src/lib/task.f), so that wait can take the CURL loop's hint for another call, and the task then parks with that call's read answered and no hint left: the call stalls until a later hint or the earliest RESEND-DUE (the Opus re-review of serve-take, finding A; inferred, not yet reproduced). Acceptance: a src/lib/net/model-test.f case of two calls on one task, one sent again after E-TIER through a recorder that waits while the other's reply arrives, shows the other call's answered read served with no wait for a later hint; spec/ModelCall.tla's invariant that a parked owner with a started call's read answered has a hint pending holds under TLC. Depends: none. Claim: agent=phil workspace=.jj-ws.noindex/lost-hint.
