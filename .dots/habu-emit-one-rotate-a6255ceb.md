---
title: Emit one rotate for a constant rotate idiom
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T09:38:57.872009+01:00"
---

Problem: T0 builds a 64-bit rotate from two shifts and an or (3 instructions on arm64, 4 on x86-64). Only src/lib/siphash.f ROUND writes the idiom (6 times, `dup n lshift swap 64-n rshift or`), costing about 168 of SIPHASH:BYTES' 607 instructions per 32-byte input (Habu 560b330a). Not started: no measured hot path needs it yet (Zen's score map, the measured one, left MAP). Design from lane jb-rotate (2026-12-21): match the seven tokens at a one-cell dup in COMPILE-TOKEN and LOWER-STEP (REPLAY's ?do becomes an index walk), emit through a new t0-emit.f seam EMIT-ROTATE-LIT ( vreg n -- ) filled by arm64 (extr/ror #imm, a new asm.f encoder), x86-64 (ENC-ROL-RI8) and Wasm (i64.rotl); copy words keep their seven steps. Acceptance: when a measured hot path needs it, every input's value unchanged (test/compiler/rotate-literal.f on all targets), one rotate per idiom in siphash's disassembly, and the convergence check passes. Depends: a measured hot path. Claim: unassigned.
