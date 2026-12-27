---
title: Multiply packed vectors by vector instructions
status: open
priority: 3
issue-type: task
created-at: "2026-12-27T09:36:27.443803+01:00"
---

Problem: a search by meaning compares half-precision vectors of 1,024 numbers a number at a time; the whole of a search's time on Zen's store is that scan. A NEON kernel measured in C beside it is several times faster (/tmp/jarvis-vec-real/neon-test.c). Acceptance: a Habu word gives the same bits as today's scalar sum, or its difference is told and bounded, on arm64 and x86-64, checked against the scalar word on drawn vectors. Depends: none. Claim: unassigned.
