---
title: "End a task's AIO records without visiting all"
status: open
priority: 2
issue-type: task
blocks:
  - habu-share-one-growable-8c270289
created-at: "2026-12-04T20:59:19.620989+01:00"
---

Problem: src/lib/aio.f SCRUB (:910-916) visits every record ever made at each registered task's exit (REC-CAP 0 ?do SCRUB-ONE), so n tasks ending with n records out cost about n^2 visits. Acceptance: a task's exit visits only its own records; ending a task costs the same with 1 and with 10,000 records held by other tasks, measured; the aio tests pass. Depends: Move CURL's and AIO's records onto ROWS. Claim: unassigned.
