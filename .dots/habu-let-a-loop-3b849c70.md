---
title: Let a loop end with a stale cell made fresh
status: open
priority: 2
issue-type: task
created-at: "2026-12-31T18:39:54.070140+01:00"
---

Problem: a cell that a catch left stale before a loop and that the body makes fresh is rejected at 'until' though nothing reads the stale one. Acceptance: the loop is accepted, and a read of the stale cell in the body is still E-STALE-READ. Depends: none. Claim: unassigned.
