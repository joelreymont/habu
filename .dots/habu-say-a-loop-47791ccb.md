---
title: Say a loop lost a cell when its mark went
status: open
priority: 2
issue-type: task
created-at: "2026-12-31T14:48:16.297988+01:00"
---

Problem: a cell stale at a loop's end whose entry lost its mark is E-STALE-READ at the loop's close instead of E-LOOP-CARRIED, which names what to do: src/core/checker.f ROW-META= answers false when only one side is stale (inferred, not shown). Acceptance: the loop's close names the loop-carried cell. Depends: none. Claim: unassigned.
