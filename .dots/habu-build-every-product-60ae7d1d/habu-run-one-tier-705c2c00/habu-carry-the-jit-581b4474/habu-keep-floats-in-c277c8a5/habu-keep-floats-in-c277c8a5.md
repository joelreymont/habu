---
title: Keep floats in float registers on wasm
status: closed
priority: 2
issue-type: task
created-at: "2026-10-29T09:56:38.306358+02:00"
closed-at: "2026-12-04T02:06:29.099888+01:00"
---

Problem: tier 0 keeps floats in float vregs on arm64 (d16-d31, src/habu/t0-arm64.f NFREG) and x86-64 (xmm1-xmm15, src/habu/t0-x64.f NFREG), but wasm has none (t0-wasm.f sets EMIT-IREGS-N to NVREG), so every float operation there moves its operands out of i64 locals and the result back (an i64/f64 reinterpret each way), and a float bind's or fetch's class guess goes to integer. Joel asked that Habu's float code be fixed for arm64 and x86 both (2026-12-03); Maki's viewer runs as wasm. Acceptance: wasm float vregs as f64 locals, declared only in a unit that uses them, every 64-bit moving seam word choosing its instruction by class, each float operation the bare instruction on float vregs; a float loop's code has no reinterpret between its float operations; the suites that run tier 0 pass, wasm-device with no added failure. Depends: none. Claim: tim (workspace tim-cg1c).
