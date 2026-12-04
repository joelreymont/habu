---
title: Swap a float without an integer move
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T02:34:22.696782+01:00"
---

Problem: a swap that reloads a float from memory fills an integer register and then moves it to a float register (fmov on arm64), as t0.f's register-class comment states; every float shuffle through memory pays a move. Acceptance: test/code-dump-arm64.f has a case of a copy word ( ^r r -- r ) swap @ f+ whose mentioning word's decode lacks fmov, and the code-dump suite passes. Depends: none. Claim: unassigned.
