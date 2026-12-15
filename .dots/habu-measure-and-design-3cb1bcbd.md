---
title: Measure and design passing stack cells across calls in registers
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T21:22:03.319634+01:00"
---

Problem: on the Zen load (master 22efffb3 counter build, /tmp/jb-t0locals/zen-ctr2.log, since removed), T0 code spent 14.0% of user instructions spilling and filling data-stack cells around calls and 4.38% popping arguments into locals: Habu words pass their stack in memory, so every call spills the virtual stack and every callee fills it again. Acceptance: the share counted again on current master (a throwaway counter build, never committed); if it is 2% or more, a design (with an adversarial review before any build) for passing the top data-stack cells across a call in registers on arm64, covering catch and throw, tasks, callbacks, execute, inline copy words, does>, the checker's records of word effects, the x86-64 and Wasm backends and the debugger and profiler views; else this dot closes with the number. Depends: none.
