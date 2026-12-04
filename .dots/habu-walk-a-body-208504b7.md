---
title: "Walk a body row's stale tail in two loops"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T22:46:12.918886+01:00"
---

Problem: XPORT-TAIL-MOVE (src/core/checker.f near :25792) and INFER-FRESH-CLAIM (src/core/check-walk.f near :1529) loop over a body row's cells and stop at its tail; a stale tail (MK-STALE-ROW) may hold more cells, which they skip. Acceptance: both treat a stale tail's inner cells as the cells of the same row without the wrapper, with a program whose answer changed if one exists; the checker suites pass. Depends: none. Claim: unassigned.
