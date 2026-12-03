---
title: "Run Habu's test runner on windows-x86-64"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T17:13:11.993838+01:00"
---

Problem: test/run.f cannot run on Windows: test/gate-pool.f:46 requires process-fork.f for KILL-GROUP (:479), DEATH-PIPE (:733) and SPAWN-REAPER (:847), and src/lib/test/runner.f:200, :233 and src/lib/test/stderr.f:34, :45 use fcntl and dup2, which src/os/windows-x86-64/rows.f lacks. It needs a Windows pool (process creation, job objects for groups) and handle-based capture. Acceptance: on pulsar a windows-x86-64 hb runs test/run.f -- fs-mutate process-env with rc 0. Depends: none. Claim: unassigned.
