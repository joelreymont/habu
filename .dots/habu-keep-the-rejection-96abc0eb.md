---
title: "Keep the rejection flags' addresses private"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:59:37.370356+01:00"
---

Problem: REJECTION:JSON ( -- ^bool ), DEST, TEXT-LEN and QUIET ( -- ^n ) (src/core/rejection.f) are public words of the engine that answer addresses of its own cells. JSON's lies in the main region, so `REJECTION:JSON BYTE-VIEW REJECTION-JSON-CELL - CELL-VIEW` is the region's base, which habu-make-the-main-9c45a882 takes from programs. Acceptance: no public word of REJECTION answers an address; a program and the tests set and read the JSON flag by value; the expression above does not load; what only the engine's own files read is private to them. Depends: habu-make-the-main-9c45a882. Claim: unassigned.
