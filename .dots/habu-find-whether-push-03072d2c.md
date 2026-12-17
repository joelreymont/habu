---
title: "Find whether PUSH-TERM reads a stale wrapper's family"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T07:03:16.510731+01:00"
---

Problem: PUSH-TERM (src/core/checker.f near :14218) unstales its term r for the layout and hidden tests, then passes the raw r to LAYOUT-WIDTH-OPEN? and LAYOUT-PUSH-FIELDS, which read PARAM> fields; CELL>FAM's comment (near :7156) says a raw PARAM> read of a stale wrapper reads a garbage family. Either r is never stale there and the unstale is dead, or those calls read garbage (review of change ykwrkyln). Acceptance: shown from the code and a probe whether a stale r reaches PUSH-TERM; if it can, a test that fails on master and the fix at the cause; if it cannot, the dead unstale removed with the reason beside it; the 9351 programs identical. Depends: none.
