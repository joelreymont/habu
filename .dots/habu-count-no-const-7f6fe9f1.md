---
title: Count no constant-divisor / or mod as a call
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T23:10:43.050842+01:00"
---

Problem: TOKEN-USES (src/habu/t0.f near :3101) counts operation codes 4 (/) and 26 (mod) as calls on every target, but arm64's DIV2 (near :801) lowers them inline, so the frame-placement walk treats a loop with `2 /` as calling: `: NQS ( n -- n ) begin dup 0 > while 0 over 0 ?do KEPT loop drop 2 / repeat ;` (KEPT a keep-call word) gets its frame at the word's start instead of before the ?do (found by the loop-hoist review). Acceptance: TOKEN-USES asks the emitter whether / and mod lower to a call where they stand (as it asks EMIT-FMA? for fma), so an inline division is no use; a code-dump test with NQS failing on master's engine; arm64 first with x86-64 and Wasm byte-identical; the 9351 programs identical. Depends: none.
