---
title: Test that a waiting twin pair is made when a copy opens
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T23:12:28.340293+01:00"
---

Problem: with TWINS-OPEN's make removed (src/core/checker.f TWINS-OPEN: `IF dup TWINS-MAKE THEN` replaced by drop), checker-soundness still passes, so nothing tests that a waiting twin pair is made when either copy opens, which the twin rule's soundness rests on (file header, twin paragraph). Acceptance: a program whose verdict or message depends on that make (found by running the 9351 checker programs, the suites and probes on such a mutant build against master's), kept as a test in test/checker-soundness-suite.f that fails on the mutant and passes on master; or, if no program's result depends on it, that shown and the make deleted. Depends: none.
