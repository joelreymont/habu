---
title: Pin the x86-64 code of the atomic words
status: active
priority: 2
issue-type: task
created-at: "2026-12-11T18:30:10.893434+01:00"
---

Problem: docs/forth.md 'Habu Native Tooling Gotchas' states the memory order the atomic words give on x86-64 (plain mov, xchg, lock xadd, lock cmpxchg, mfence, from src/habu/kernel-x64.f and t0-x64.f), but no test checks those instructions: test/code-dump-x64.f checks only one lock xadd's disassembly, test/compiler/x86-64-asm.f only encoder bytes, test/x86-64-kernel-atomics.f only results; a lowering that dropped xchg or lock would pass every test and break the stated order. Acceptance: a code-dump test checks the instructions each atomic word becomes on x86-64, as test/code-dump-arm64.f does for arm64, and fails when one is changed. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/stuart-x64atom.
