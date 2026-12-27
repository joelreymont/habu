---
title: Multiply packed vectors by vector instructions
status: open
priority: 3
issue-type: task
created-at: "2026-12-27T09:36:27.443803+01:00"
---

Problem: a search by meaning compares half-precision vectors of 1,024 numbers a number at a time, and most of a search's time on Zen's store is that scan. In C, 3 queries over 100,000 vectors take 52 ms by scalar code on raw vectors, 28 ms by NEON on packed ones and 10 ms by NEON on raw ones, with the same sums (/tmp/jarvis-vec-real/neon-test.c and its log). Acceptance: a Habu word gives the same bits as today's scalar sum, or its difference is told and bounded, on arm64 and x86-64, checked against the scalar word on drawn vectors. Depends: none. Claim: unassigned.
