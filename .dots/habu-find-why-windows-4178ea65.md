---
title: Find why Windows test summaries interleave
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T15:42:41.377570+01:00"
---

Problem: on Windows the dots suite's runner summary comes out mixed with other output, e.g. 'PASS test-runner: failureslayout/on-reopens-family-legacy-300' and 'test-runner: failuresstores kept in C:/habu-run/dpcR/t/...' (Habu src/lib/test/runner.f:358 prints 'test-runner: N failure(s)'); the same suite on Linux prints whole lines. Acceptance: the cause found and fixed so every summary and PASS line prints whole on Windows. Depends: none. Claim: unassigned.
