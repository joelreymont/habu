---
title: "Give the x86-64 engine arm64's shape"
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T19:56:43.038802+01:00"
---

Problem: the two engines differ in structure beyond their machine code: x86-64's primitives and boot are spread over src/habu/kernel-x64.f, boot-x64.f, crash-x64.f, t0-x64.f and src/arch/x86-64/kernel.f, rt.f, fault.f, float.f, while arm64's are in habu1.f, habu2.f, boot.f and crash.f (Joel 2026-12-23: "should it not be the same?"). Acceptance: a census lists every structural difference (file, mechanism, how a piece is reached or tested), each with its arm64 and x86-64 sites; each difference that is not the machine code itself becomes a child dot and is made the same, arm64's shape the target unless x86-64's is better. Depends: none. Claim: unassigned.
