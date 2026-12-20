---
title: "Export T-REPORT's ok line"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T17:26:16.489448+01:00"
---

swai's test runner must compare a file's output with the line T-REPORT prints for a clean run ('test: ok', assert.f:202), which exists only as a literal inside T-REPORT. Add T-OK$ ( -- str ) and have T-REPORT print it. Full text: swai /tmp/stuart-trfold/review.md finding 4. Requested by swai, 2026-12-20.
