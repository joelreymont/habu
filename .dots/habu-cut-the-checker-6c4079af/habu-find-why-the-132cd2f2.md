---
title: Find why the linear count walks rows
status: closed
priority: 2
issue-type: task
created-at: "2026-11-06T13:05:45.585125+02:00"
closed-at: "2026-12-15T15:17:03.377992+01:00"
---

Problem: LIN-DELTA (src/core/checker.f:9721-9733), called by LIN-CHECK after LIN-SNAPSHOT (:9414-9418), walks both whole stack rows twice, on the current rows and on the snapshot, through LIN-TOTAL and LIN-ROW-COUNT (R-RES and LIN-TYPE-COUNT per cell, :9403-9411) for every applied word (callers :10708-10711, :10754-10843, :10992-10994, :26996, :27018, :27364-27376, :28767-28802), so the cost per token grows with stack depth (LIN-ROW-COUNT 40% at N=128). Root cause: which callers run per token, how many cells each walk visits, and whether the count can be known without walking (no linear type in the rows, or a count kept as cells are pushed and popped). Reproducer: syn-{0,2,8,32,128}.f (package SYN-N: N pushes then N drops per definition; copied from tim). Baseline on installed hb 2026-11-06 (Mac, /usr/bin/time -l): syn-128 106.17e9 instructions 9.3 s, syn-8 22.35e9, syn-0 0.27e9 (startup). Acceptance: a reported cause with counts and an experiment measured on syn-128; the fix is a second brief. Keep any experiment inside the LIN rows and their callers (jerry 2026-11-06). Files: src/core/checker.f (read; experiment only). Verify: instructions retired before and after. Depends: none. Ownership: carl, worker lane. Claim: unassigned.

An earlier experiment, kept as change tunvzxqw (9e9a613b), counted only the cells above the snapshot; measure base and experiment on master first.
