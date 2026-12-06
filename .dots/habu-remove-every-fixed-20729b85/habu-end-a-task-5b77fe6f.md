---
title: "End a task's AIO records without visiting all"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-04T20:59:19.620989+01:00"
closed-at: "2026-12-06T23:34:59.056355+01:00"
---

Problem: src/lib/aio.f SCRUB (:872-878) visits every record ever made at each registered task's exit (RECS ROWS:BOUNDS ?do SCRUB-ONE), so n tasks ending with n records out cost about n^2 visits. Acceptance: a task's exit visits only its own records; ending a task costs the same with 1 and with 10,000 records held by other tasks, measured; the aio tests pass. Depends: none. Claim: unassigned.
