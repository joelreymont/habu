---
title: "Share one inotify instance among a process's DB commit waits"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T13:44:07.046533+01:00"
---

Problem: DB:AWAIT-COMMIT opens an inotify instance per waker (src/lib/db.f NOTICE-OPEN ~3128, from AWAIT-COMMIT ~3252), and inotify instances are a per-user kernel limit (128 by default; spark's agents hold 84-120), so a process with many waiting tasks, or a host whose other programs hold many, fails E-STORE-FILE EMFILE (db-commit-notice failed so in a suite run, 2026-12-22). Acceptance: design first; a process's commit waits do not each take an instance; tests. Depends: none. Claim: agent=jerry.
