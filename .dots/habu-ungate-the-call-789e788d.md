---
title: Ungate the call-cost parts on x86-64 and Wasm
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T09:13:04.907585+01:00"
---

Problem: the call-cost design's parts (habu-cut-what-calls-1eaeb9db: replay every copy word, call steps, tail position by what follows, `abs` inline) are gated to arm64 so x86-64 and Wasm output stays unchanged while x86-64 work waits; a gate kept only for delay is a machine asymmetry. Acceptance: each part runs on x86-64 and Wasm, their suites pass on an x86-64 host and the Wasm runner, and the gates are deleted. Depends: an x86-64 host; Joel 2026-12-16 (interview): x86-64 work waits while pulsar is unreachable.
