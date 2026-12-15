---
title: Stamp closed keys with one counter
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T22:21:59.024008+01:00"
---

Problem: KEY-STAMP (src/core/checker.f near :4803) is LINK-GEN | TFM-EPOCH<<32, and LINK-GEN is never reset, so once it passes 2^32 in one process (a long LSP or REPL session) its high bits land in TFM-EPOCH's: a cell stamped 2^32 link moves earlier with an even TFM-EPOCH reads as current with the next epoch, and TYPE-KEY@ answers a stale key, which can skip a scope or cast raise. Acceptance: the stamp is one counter that LINKS-MOVED and TFM-EPOCH+ both move, compared whole; a zeroed cell never holds; every verdict and message unchanged on the 9351 programs; the Zen load not rising; stage 3 = stage 4; signature-nesting and checker-soundness pass. Depends: none.
