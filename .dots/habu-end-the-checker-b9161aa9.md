---
title: "End the checker's re-pairing passes by a measure"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T03:01:04.699661+01:00"
---

Problem: PASS-AGAIN? (src/core/checker.f) repeats while U-MOVE moved a variable, and U-MOVE accepts a move that only fits, not one strictly above the old value (TERM-UNDER? exists, unused there), so any pair judged under two roles rebinds forever (dot habu-bound-the-checker-4a6ee28f: /tmp/jerry-unm/q/g1.f grows past 21 GB). Acceptance: each move strictly raises its variable, so the passes end on every program; g1-g4 and the suites keep their answers. Depends: habu-bound-the-checker-4a6ee28f. Claim: unassigned.
