---
title: Take a shared flock in FS-LOCK
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T15:59:59.131037+01:00"
---

Problem: src/lib/fs-lock.f offers only an exclusive flock (TRY, WAIT) and src/lib/os-file/posix.f defines no LOCK-SH, so a program that many runs hold at once while one alone may clean up (Tender's test/tenderd/zen-db.sh build cache: flock -s on every run, flock -n -x for its 8-day expiry) cannot be written in Habu. Acceptance: FS-LOCK can wait for and try a shared lock on a descriptor, on POSIX and Windows; a shared holder keeps an exclusive try from succeeding and two shared holders coexist, shown in src/lib/fs-lock-test.f. Depends: none. Claim: agent=stuart-worker workspace=.jj-ws.noindex/shared-lock.
