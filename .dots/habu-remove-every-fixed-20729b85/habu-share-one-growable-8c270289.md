---
title: "Move CURL's records onto ROWS"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T14:50:04.846382+01:00"
---

Problem: curl.f grows its record table by CAS-appended chunks and finds a record by walking them. Acceptance: CURL takes and gives back ROWS rows, as AIO does; its chunk chain, REC walk, static chunk, REC-CHECK and FREE and CLAIMING states are gone; the curl tests pass. Depends: none. Claim: unassigned.
