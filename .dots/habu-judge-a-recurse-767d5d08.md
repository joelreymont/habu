---
title: Judge a RECURSE hand-off alike in every arm order
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T11:45:12.107790+01:00"
---

Problem: with `: MK ( -- ) create ; parses: MK 1` / `MK MADE` / `TYPED-VARIABLE KV [ -- ]` / `: RUNL ( [ -- ] -- ) MADE drop KV ! ;`, `: P ( [ -- ] n -- ) dup 1 = IF drop RUNL ELSE dup 2 = IF drop drop [: parse-name drop ;] 1 recurse ELSE drop KV ! THEN THEN ;` is left to the run at the recurse, while the five other orders of the three arms are E-MISMATCH there. QUOT-PAIR's NS-LEFT arm (src/core/checker.f about :6281, :6313) leaves the word while the block is NS-LEFT; the later store raises the block to NS-KEPT, but LEFT-NAMED! keeps the first left, so the rejection at the same token loses. Sound, but weaker than the static check can give. Acceptance: all six orders are E-MISMATCH at the recurse, a test. Depends: f8c5b3f3. Claim: unassigned.
