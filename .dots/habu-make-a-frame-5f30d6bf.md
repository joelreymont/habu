---
title: Make a frame only on paths that call in tier 0
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T22:26:27.095076+01:00"
---

Problem: tier 0 places a word's frame record (stp/mov/ldp on arm64; push rbp on x86-64) at entry whenever the word calls anywhere (src/habu/t0-arm64.f near :401-450, t0-x64.f near :284-298), so a path that returns before any call still pays it: on R-RES and T-RES alone that is 3 x 48,526,214 = 145.6M instructions (0.98% of the Zen load, master d668a98a), and T-UNSTALE (9.25M calls) and every word with early exits pay the same. Acceptance: on arm64 a word's frame is made only on the paths that reach a call (shrink-wrapping, design /tmp/jerry-bugs/shrinkwrap-design-result.md), with the debugger, breakpoints, the profiler's return addresses, catch/throw and perf's frame-pointer unwinding as they are today; the 9351 programs identical; stage 3 = stage 4; the Zen load's instructions lower. x86-64 and Wasm keep a frame at entry (habu-make-a-frame-2e70459f, waiting for an x86-64 host). Depends: none.
