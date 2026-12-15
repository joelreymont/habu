---
title: Find why an empty stack walks row chains
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T15:43:31.387949+01:00"
---

Problem: a definition whose body runs over an empty data stack (syn-0) costs 0.9M instructions more than one over two values (syn-2) with more tokens, and only at N = 0 R-COMPRESS (999 calls), RV-NEXT? (6034) and R-RES-WALK (1844) run, so row-variable chains are walked when nothing sits under the body (master 8d6f7971, /tmp/jb-pertok). Acceptance: the cause shown with exact counts; fixed at its cause if the walks do work a deeper stack does not need, with every verdict and message unchanged on the 9351 programs, the Zen load not above master and the nine suites passing; otherwise a comment at the cause says why. Depends: none.
