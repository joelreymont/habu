---
title: "Move CURL's records onto ROWS"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-04T14:50:04.846382+01:00"
closed-at: "2026-12-06T23:14:59.087481+01:00"
---

Problem: curl.f grows its record table by CAS-appended chunks and finds a record by walking them. Acceptance: CURL takes and gives back ROWS rows, as AIO does; its chunk chain, REC walk, static chunk, REC-CHECK and FREE and CLAIMING states are gone; the curl tests pass. Depends: none. Claim: unassigned.
