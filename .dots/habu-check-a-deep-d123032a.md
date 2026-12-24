---
title: Check a deep quotation nest in linear time
status: open
priority: 2
issue-type: task
created-at: "2026-12-24T06:25:26.579398+01:00"
---

Problem: checking test/split-str-deep.f's 1023-deep QUOT-CALL nest takes 9.2 s, growing about cubically (k=512 1.5 s, 768 3.1 s): ES-TASK+ dedups tasks by a linear scan (src/core/checker.f:18118), ES-FROM (:18191) resets the task list per number, OWN-STATED (:8268) scans too (perf: 61.7% and 10.9%; /tmp/jerry-bugs/measure-slow.md, 2026-12-24). Any program near EFFECT-DEPTH-MAX pays it. Acceptance: the 1023-deep check costs about linear in depth (report k=128..1023); split-str's entry drops accordingly; checker tests pass on the second stage. Depends: none. Claim: unassigned.
