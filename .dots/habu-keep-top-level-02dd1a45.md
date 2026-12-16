---
title: Keep top-level rows past a variable-table growth
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T17:20:07.668817+01:00"
---

Problem: the kept top-level row (KEEP-CAP in src/core/checker.f, from change ktrktyttlnxr) stops keeping once TV-CAP grows and resumes only at the next NEW, because kept events lower no pool counter; on the Zen load that copies 23,545 of 69,668 plain ends (Zen instructions -0.77% where carrying every plain end could save about 1.95%). Acceptance: when the variable table would grow, the kept row is saved and every pool released back to where the first kept event began, so keeping resumes at once and memory stays bounded; exact (the 9351 programs identical); the Zen load's instructions lower and cycles no higher than with the cap rule; peak RSS no higher. Depends: none.
