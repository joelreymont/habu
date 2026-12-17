---
title: Ungate the call-cost parts on x86-64 and Wasm
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T09:13:04.907585+01:00"
---

Problem: the call-cost design's parts (habu-cut-what-calls-1eaeb9db: replay every copy word, call steps, tail position by what follows, `abs` inline) are gated to arm64 so x86-64 and Wasm output stays unchanged while x86-64 work waits; a gate kept only for delay is a machine asymmetry. Ungating part 1 also drops the LOSE in WORD-CALL (src/habu/t0.f) that keeps a word mentioning a flag-leaving copy word from being a copy word on every target: on arm64 the LOSE costs 4.8M instructions of the Zen load (12,555.2M with copy words recorded through such mentions against 12,560.0M with the LOSE; master 12,687.0M). Until then TOKEN-USES judges a compare-ending copy word on x86-64 and Wasm by the token after the walk's cursor (BRANCH-NEXT? at ORD), not t's next, which misplaces frames (speed only); ungating deletes that read. Until then CALLS? counts no copy word as a call on x86-64 and Wasm, so loops there that mention a called copy word (AT-OFF, HOLDERS, REBASE) count as leaf loops (speed only); ungating makes CALLS? read the predicate on every target. Acceptance: each part runs on x86-64 and Wasm, their suites pass on an x86-64 host and the Wasm runner, and the gates are deleted. Depends: an x86-64 host; Joel 2026-12-16 (interview): x86-64 work waits while pulsar is unreachable.
