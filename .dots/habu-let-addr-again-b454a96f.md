---
title: Let ADDR-AGAIN? see past a call in a skipped arm
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T05:51:25.205652+01:00"
---

Problem: src/habu/t0.f ADDR-AGAIN? walks a unit's tokens in text order and answers false at the first call, even one in an arm the path that mentions the address again does not take, so the build drops its fact: 14.79M instructions on the Zen load (CHECK-SCAN-WALK's token loop TBLEN and TBASE 3.17M builds each, its `\` test TBASE 0.56M, U-DRAIN's exit UOK 0.49M; change nzzwsptlrnko's count). Acceptance: an address mentioned again on some path with no call before it keeps its fact; the 9351 programs identical; x86-64 and Wasm output byte-identical; the Zen load's instructions lower and cycles not higher. Depends: none.
