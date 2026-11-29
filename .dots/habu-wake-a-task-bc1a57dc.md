---
title: Wake a task whose resent call is ready at arm
status: active
priority: 2
issue-type: task
created-at: "2026-11-29T23:05:28.488233+01:00"
---

Problem: src/lib/net/model.f:5198 RECEIVE-STARTED resends inside SERVE (RESEND-STEP, TIER-STEP); when the resent transfer ended before ARM (model.f:4495-4496), CURL:NEXT-ARM (src/lib/net/curl.f:2197-2216) marks the read answered without a wake, SERVE answers false, and the owner TASK:WAITs forever (Zen's ingestion worker, then its server's stop). spec/ModelCall.tla's WaitAny guard req[c] \notin Answered hides it. Reproducer: /tmp/phil-lanes/evhang-report.md. Acceptance: a SERVE that answers false leaves no answered read; the spec parks on what the caller knows; Zen's server.f stop no longer hangs. Depends: none. Claim: agent=phil workspace=.jj-ws.noindex/serve-take.
