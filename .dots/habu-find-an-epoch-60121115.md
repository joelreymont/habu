---
title: "Find an epoch's class record in constant time"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T01:27:50.521660+01:00"
---

Problem: src/lib/arena.f:306-317 RECORDED walks the current epoch's kept records newest first (15 instructions a step) on every FITS, CARVE and ADD-SPAN, so a byte of record layout reorders the classes and moves compile costs (addr2-report.txt: an 8-byte plan pad moves star60 by -9,555). Acceptance: RECORDED and FRESH? take constant steps and answer exactly as today (record counts, SKIP bytes and statements identical); addr2's pad reproducer no longer moves the class-4 walk; no corpus case slower past 1 in 10,000. Depends: none. Claim: unassigned.
