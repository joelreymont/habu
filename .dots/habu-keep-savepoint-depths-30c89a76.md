---
title: Keep savepoint depths in step on a failed grow
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T22:33:51.889770+01:00"
---

Problem: RBF-PUSH (src/core/check-walk.f) raises RBF-DEPTH before EXT-SAVE (src/core/type-family.f) grows the family and schema savepoint stacks (TF-RBF-ENSURE, SCH-RBF-ENSURE), and TF-SAVE raises TF-RBF-DEPTH before SCHEMA-ROLLBACK-SAVE grows its stack; a grow that throws leaves the depths raised so far one above the stacks below them, and every later restore pairs a checker savepoint with another scope's family and schema marks. Acceptance: every stack a push writes has room before any depth rises, so a throw from a grow leaves each depth as it was. Depends: none.
