---
title: "Run Habu's test runner on windows-x86-64"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T17:13:11.993838+01:00"
---

Problem: test/run.f has not run on Windows. What stopped it, a pool that forked its reaper and a runner that called fcntl and dup2, is gone from test/gate-pool.f and src/lib/test; what still stops it is not known. Acceptance: on pulsar a windows-x86-64 hb runs `test/run.f -- fs-mutate process-env` with rc 0. Depends: none. Claim: unassigned.
