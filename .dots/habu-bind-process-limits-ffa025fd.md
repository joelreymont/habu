---
title: Bind process limits once
status: open
priority: 2
issue-type: task
created-at: "2026-11-29T06:42:45.909525+01:00"
---

Problem: the getrlimit and setrlimit bindings, RLIMIT-AS and a 16-byte limits block are written out in six test files (src/lib/fd-test.f:33-34,58; src/lib/aio-test.f:95,101; test/svg-pdf-e2e.f:46-47; test/task-prepare-failure.f:14,24-25; test/address-cell-oom-child.f:10-13; src/lib/net/http-test.f) and no library owns process limits. Acceptance: one library module reads and sets a process limit and all six use it. Depends: none. Claim: unassigned.
