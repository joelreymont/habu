---
title: Ungate the call-cost parts on x86-64 and Wasm
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T09:13:04.907585+01:00"
---

Problem: the call-cost design's parts (habu-cut-what-calls-1eaeb9db: call steps) are gated to arm64 so x86-64 and Wasm output stays unchanged while x86-64 work waits; a gate kept only for delay is a machine asymmetry. Part 2's gate is NEMIT:CALL-STEPS? (src/compiler/native/emission.f), true for arm64 alone: x86-64 and Wasm call a copy word holding a call step (LOWERS?, so EACH-MENTION counts none of its addresses there), and their images lay it as a plain word, its flags without DNAME-COPY and no steps (src/habu/link-band.f LAID-COPY?); ungating deletes the predicate and LAID-COPY?. Branch steps (STEP-IF, STEP-ELSE and STEP-THEN, src/compiler/native/dict.f) share part 2's gate: on x86-64 and Wasm LOWERS? and UNLOWERED? (src/habu/t0.f) call a copy word holding one, which EACH-MENTION and TOKEN-USES then count as a call, and LAID-COPY? lays it as a plain word (NDICT:HOLDS-BRANCH?); ungating deletes UNLOWERED? and HOLDS-BRANCH? with the predicate. The predicate also keeps a replay from dropping a constant local, which each read would rebuild, and a local no step reads (PLACE-REPLAYED in src/habu/t0.f): x86-64 and Wasm bind both to slots; ungating drops that read. Until then src/habu/debug.f's COPY-NOTE tells an x86-64 user that a word holding a call step is copied into its callers, though x86-64 calls it; ungating makes the note true there. Acceptance: each part runs on x86-64 and Wasm, their suites pass on an x86-64 host and the Wasm runner, the gates are deleted. Depends: none.
