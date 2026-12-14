---
title: Run a quotation on a deep stack without copying the stack
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T09:57:03.655734+01:00"
---

Problem: RSEXEC (src/core/checker.f near :29627), for an execute, catch or dip whose quotation's data input is open (dopen) or whose output tails differ from its input tails, cuts the caller's row with ROW-RUN-CUT (via ROW-RUN-AT / ROW-CUT-KEEP), which copies the whole data row, so each such step costs time proportional to stack depth; its row variable is older than the cells above it, so the row occurs check by age (commit 9357c02d) cannot skip that walk either. Acceptance: running a quotation costs the same at stack depth 16 and 512 (a growth case in test/signature-nesting.f with execute, using WORK); the Zen load's instructions do not rise (/tmp/jb-real6/run.sh zen); every verdict and message unchanged on the 9351 programs; the nine suites pass. Depends: none.

Paused: Joel's interview answer 2026-12-14 put real-load costs first; resume when he says.
