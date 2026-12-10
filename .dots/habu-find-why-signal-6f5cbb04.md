---
title: "Find why signal-test's RACE-RUN deadline expired"
status: active
priority: 2
issue-type: task
created-at: "2026-12-11T00:14:57.542328+01:00"
---

Problem: src/lib/signal-test.f:723 RACE-RUN failed E-PROC-TIMEOUT ('a deadline expired') in a full suite on spark at load 259. Acceptance: the cause named with a reproducer, and the test or the code fixed there so it holds at that load. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/sig-race.
