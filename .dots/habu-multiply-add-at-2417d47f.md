---
title: "Multiply-add at the machine's speed in FMATH"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T23:02:06.216042+01:00"
---

Problem: FMATH's FMA (src/lib/fmath.f:677) is musl's fused multiply-add ported to integer arithmetic: 41.5 ns per call, 99 of the 199.5 ns of ATAN2's common call on spark (measured per word, 2.49 calls per ATAN2), against 1.1 ns for a plain multiply and add. arm64 has the instruction; x86-64's FMA3 extension is on pulsar; Wasm's core set has none. The correctly rounded FEXP, FLN and FPOW ports will call it too. Acceptance: FMATH's fused multiply-adds run at the instruction's speed on arm64 and x86-64 with every FMATH test keeping its bits, and ATAN2's common-call time measured before and after on spark and pulsar. Depends: none. Claim: unassigned.
