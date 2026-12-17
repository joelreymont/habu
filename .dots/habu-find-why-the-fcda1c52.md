---
title: Find why the GPU sandbox check fails at random
status: active
priority: 2
issue-type: task
created-at: "2026-12-17T12:09:48.763817+01:00"
---

Problem: test/browser chrome suite, assertion "OPEN-SANDBOXED's GPU process shows Seccomp: 2 in its status" failed once (expected 2, got 0) and passed on a rerun of the same code, on spark at load near 40 (12-17). Its cause is unknown. Acceptance: the cause found and shown by a reproducer, then fixed at it. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/seccomp-hunt.
