---
title: "Bound a regex pattern's compile"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T00:52:16.952334+01:00"
blocks:
  - habu-reject-a-replace-05adb1ac
---

Problem: src/lib/sparql/runtime.sql bounds a pattern's size by its 4 MiB rule, which does not count what PostgreSQL's compile of it takes: REGEX with abc(?:(?:.?){255}){3} compiles for 4.0 s, and 30 to 40 such patterns in one session use up 1 GiB. The rejection also prints the translated pattern, not the one the query wrote. Acceptance: a pattern whose compile would pass a stated time or memory is rejected before PostgreSQL compiles it, its text as the query wrote it; every corpus pattern still runs. Depends: 05adb1ac.
