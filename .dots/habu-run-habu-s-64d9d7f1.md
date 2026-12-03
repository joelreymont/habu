---
title: "Run Habu's test runner on windows-x86-64"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T17:13:11.993838+01:00"
---

Problem: test/run.f cannot run on Windows: src/lib/test/runner.f:200 calls fcntl F_DUPFD_CLOEXEC and src/lib/os-limit.f:34 declares getrlimit, which fails E-FFI-LIBRARY there (fs.f requires os-limit.f), so suites such as fs-mutate run only on POSIX. Acceptance: on pulsar a windows-x86-64 hb runs test/run.f -- fs-mutate process-env with rc 0. Depends: none. Claim: unassigned.
