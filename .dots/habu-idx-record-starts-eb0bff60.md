---
title: Index record starts once per image write
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:24:04.474972+01:00"
---

Problem: linker.f:1748 SAME-START, called by link-data.f:328 EXPORT-SOURCE, scans all records per alias: 9.6% of a warm engine build. Acceptance: one table from code start to lowest record per write; warm engine build measured before/after; engine bytes unchanged. Depends: none. Claim: unassigned.
