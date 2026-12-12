---
title: Call a tick while a capture runs
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T13:59:05.419686+01:00"
---

Problem: a caller of a process capture (PROCESS's RUN-ARGV-ENV-CAPTURE-OUTCOME) cannot look at the child while it runs; the capture polls until its deadline, so Tender's test runner can only judge a suite by wall time, which uncapped load beats (Tender dot Tender-tell-a-hung-571688e4). Acceptance: PROCESS:WITH-TICK ( [ -- ] ms [ -- ] -- ) runs body with tick called every ms while a capture of this task runs; a throw from tick ends that capture as a throw from STOP does (tree killed, descriptors closed, child reaped, OUT-LEN and ERR-LEN keep what was read); task-local; the previous tick is back after body; Capture.tla's header names the tick among what acts only through Fail; a regression test shows each. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/tick.
