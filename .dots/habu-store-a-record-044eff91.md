---
title: Store a record past the displacement limit without an add per place
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T02:44:43.420583+01:00"
---

Problem: src/habu/t0.f DO-STORE with REACH (wqylzuuz) moves the base past the target's displacement limit when a record's top place is beyond it (arm64: 4 KiB u8, 8 KiB u16, 16 KiB u32, 32 KiB cell; Wasm: CTX-BASE), so every lower place gets a negative displacement neither arm64 nor Wasm encodes and costs an EMIT-ADD; the old code paid an add only for the places past the limit (/home/joel/carl-briefs/zen-load/rcopy2rv-report.txt finding 4). Acceptance: such a store emits no more adds than the places past the limit need; output equal to today's. Depends: wqylzuuz on master. Claim: unassigned.
