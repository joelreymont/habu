---
title: "Drop the JSON writer's size checks"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T20:18:29.427919+01:00"
---

Problem: src/lib/json/write.f JW-SIZE+ (:136), JW-ROOM (:145, with JW-MAX-N :142) and JW-QUOTED's first JW-ROOM/JW-REBASE (:414-416) test at run time sizes that real memory already bounds (a str's length, sums of two of them), against Habu's rule of no runtime checks. Acceptance: the tests are gone, with the tests that only exercised them; JSON writer tests pass. Depends: none. Claim: unassigned.
