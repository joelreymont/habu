---
title: "Make the pg suite's opens wait for room on a full server"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T14:25:32.577448+01:00"
---

Problem: the pg suite fails when the shared zen-test server is full from other processes' load (53300 too many clients at PG-TEST:OPEN-AT in DEADLINE-CASES, 2026-12-15 13:59; /tmp/jb-pgconn), because its test opens fail on the first 53300 while Habu's pool waits and retries by design (src/lib/pg-pool.f header); the shared server is the bound every client shares, and no code caps connections (AGENTS.md), so a test that fails on another process's load is the defect (stuart, /tmp/stuart/bench-conn/for-jerry.md). Acceptance: every connection the pg and pg-share suites open (PG-TEST:OPEN-AT and the capacity cases) waits for room as the pool does, polling with a deadline and never sleeping a fixed time, so a full server delays a case and never fails it; a case that tests behaviour at the server's limit makes that condition itself instead of depending on others' load; a test shows an open waits through a 53300 it makes for itself alone, never by filling the shared server (a test role with a CONNECTION LIMIT, which answers the same 53300 for that role only, released as its holder closes); the suites pass. Depends: none.
