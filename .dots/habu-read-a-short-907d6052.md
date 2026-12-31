---
title: Read a short decimal by one division
status: open
priority: 2
issue-type: task
created-at: "2026-12-31T12:25:12.007281+02:00"
---

Problem: F64-TEXT:PARSE takes the same long path for every decimal, though one of at most 15 digits and a power of ten up to 22 is exactly the quotient or product of two doubles. FONT:PATH-NUMBER reads every coordinate of a drawn text by it: 60 long names take 0.36 s of a Maki sheet, 0.14 s with the short path tried inside FONT, and 415 texts gave equal bits (weltbau:/tmp/tim-van/rv-bomcolumns/keep: font-short-number.diff, f64-short.py). Acceptance: such decimals are read by one rounded operation, every result bit for bit as today's, and the 60 names' sheet shows the gain. Depends: none. Claim: unassigned.
