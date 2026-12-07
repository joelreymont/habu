---
title: "Remove the checker's on/off switch"
status: open
priority: 2
issue-type: task
created-at: "2026-11-02T13:38:50.176132+02:00"
---

Problem: the checker's on/off switch is out of programs' reach, but the engine still carries it. The compile paths call CHECK:DEFINITION directly (src/habu/interpreter.f:2495); `check@ .`, a public word (src/habu/prims.f:608), prints 0 while every definition is checked. What remains is set-check, check@ and set-preflight on both kernels (src/habu/habu1.f:1375, :3434-3535; src/habu/kernel-x64.f:2503-2562), CHECK's INSTALL (src/core/check-hook.f:722), HOOK-CELL, COMPILE-PREFLIGHT-CELL and the SUSP-HOOK pair and their comments (src/habu/layout.f:159, :721-731), the nonzero tests of HOOK-CELL (src/habu/habu2.f:397, kernel-x64.f:4130), and the stale-cell reason MD-TOP-UNKNOWN (src/core/checker.f:6481). Acceptance: the three words, INSTALL and those cells and comments are gone, from docs/forth.md:2954 too; the cast observer (src/core/checker-owner-abi.f:11) becomes a plain call or recorded data; only kernel files loaded before the checker exists compile unchecked; a cell the machine-code compiler still needs is private and set once; MD-TOP-UNKNOWN goes unless a test shows a program that reaches it; the switch's tests go (test/x86-64-kernel-engine.f:214-256), and `check@` in a program is E-UNDEFINED in a test; an engine so built builds itself to identical bytes. Depends: none. Claim: unassigned.
