---
title: Order three server tests by events
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:38:47.611355+01:00"
---

Problem: on a busy host ws-test.f DROPPED-CALL-CASE (a stop's 400 ms bound) and CROWD-CASE (512 sockets against a 30 s ping) and http-test.f HUGE-JSON-CASE (the resident set read once, nothing ordering it after the memory went back) fail; the causes are inferred. Acceptance: each cause is shown by forcing it, each case waits for the event it needs, and the tests pass while their processes are stopped and continued at random. Depends: none. Claim: unassigned.
