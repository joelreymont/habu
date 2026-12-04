---
title: "Move CURL's and AIO's records onto ROWS"
status: open
priority: 2
issue-type: task
blocks:
  - habu-close-only-the-b8ed2ba8
created-at: "2026-12-04T14:50:04.846382+01:00"
---

Problem: curl.f and aio.f grow their record tables differently (a lock, CAS-appended chunks) and find a record by walking chunks. Acceptance: both take and give back ROWS rows; their chunk chains, REC walks, REC-GROW, CHUNK-CLAIM, curl.f's static chunk, REC-CHECK and FREE and CLAIMING states are gone; the curl and aio tests pass. Depends: Close only the GENIO open a handle names. Claim: unassigned.
