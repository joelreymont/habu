---
title: Add one table of rows for every pool
status: closed
priority: 2
issue-type: task
created-at: "2026-12-04T20:59:19.582899+01:00"
closed-at: "2026-12-06T06:55:14.938168+01:00"
---

Problem: eight libraries keep their own pool of rows that tasks claim, use and give back (genio-core.f, task.f's exit rows, task records and semaphores, aio.f, curl.f, pg.f, ws.f), each growing and finding rows its own way; GENIO's close ignores the generation (dot b8ed2ba8) and its write path can reach a row another task released (dot d20d1bb5). Acceptance: src/lib/rows.f, package ROWS, with CLAIM, AT, RELEASE, OPEN, FIND, RETIRE, USE and DONE; spec/Rows.tla passes TLC and each of its mutants fails; src/lib/rows-test.f passes, a RETIRE waiting for another task's USE included; a lookup costs the same at 1 and 100,000 rows, measured. Depends: none. Claim: unassigned.
