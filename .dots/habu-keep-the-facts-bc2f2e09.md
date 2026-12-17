---
title: Keep the facts every exit of a counted loop shares
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T07:27:27.922173+01:00"
---

Problem: src/habu/t0-emit.f EMIT-LOOP-CLOSE (near :855) clears every cached fact at a counted loop's close, so in nested loops the outer head's entry-built addresses are rebuilt at every outer back edge, and ALLOC-HIGH then chains moves to put them back: the review probe NEST (`0 swap 0 ?do i 0 ?do PA @ + PB @ + loop PC @ + loop`) rebuilds PC, moves x8 to x6 and rebuilds PB and PA, 7 instructions an outer iteration (review of change ynsnoxxp). Acceptance: a counted loop's close keeps the facts its normal exit, `leave` and the `?do` skip all share; the 9351 programs identical; x86-64 and Wasm output byte-identical; the Zen load's instructions lower. Depends: none.
