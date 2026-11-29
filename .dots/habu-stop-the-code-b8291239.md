---
title: Stop the code reclaim scanning every record per rewind
status: open
priority: 2
issue-type: task
created-at: "2026-11-29T05:49:34.093024+01:00"
---

Problem: src/habu/habu1.f EMIT-DEF-OCC-RECLAIM (:2975-3000) scans every dictionary record on each cp! rewind; a consumer's library load spent about 26% of its samples there, mostly under src/compiler/native/publish.f CODE-ROOM's TRUNCATE. Acceptance: the cause of the rewinds and the scan's cost are measured, and a library load spends no time proportional to rewinds x records. Depends: none. Claim: unassigned.
