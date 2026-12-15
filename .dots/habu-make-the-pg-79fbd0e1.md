---
title: "Make the pg suite's opens wait for room on a full server"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T14:25:32.577448+01:00"
---

Problem: the pg suites' opens now wait for room (PG:CONNECT-WAITING), but cases that count connect attempts or time a step still fail on a full shared server: src/lib/pg-pool-test.f's exact connect counts (near :203-204, :288-290, :349, :366-368, :389, :427, :622, :648, :801-802) also count 53300s other clients cause, ROOM-REJECTED-CASES' role-less connect meets 53300 before its expected 28000, and pg-share's B-MS < 30000 depends on the server's load (found by the pg wait lane, /tmp/jb-pgwait); the shared server is the bound every client shares and no code caps connections (AGENTS.md). Acceptance: each such case counts or times only what its own condition causes (the refusals its own role or setting makes, told apart by their message from the server's 53300, or successful connects instead of attempts; a time the case itself bounds), so a full server delays it and never fails it; the pg and pg-share suites pass three runs while the server is busy. Depends: none.
