---
title: Give a replayed local a home across its replayed call
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T11:28:15.151535+01:00"
---

Problem: a copy word's replayed locals take no home (src/habu/t0.f THE HOMES, BIND-GROUP), so once a copy word may hold a call (change kxlmwqrmqrrz), a replayed local live across the replayed call is stored to a frame slot and reloaded: 61.7M of the Zen load's instructions (32.7M stores, 29.1M loads; CWIN-AT's i and f around CWIN-STATE, a constant f stored too; NORET-NEWEST@ spilling while x22 is free) where the callee kept it in x21/x22 (/tmp/jb-gb/w/gcls.txt, examples.txt). Acceptance: a replayed local live across a replayed call takes a free home as the callee's local did, and a slot store nothing reads or of a constant is not emitted; the 9351 programs identical; the Zen load's instructions lower. Depends: kxlmwqrmqrrz landed.
