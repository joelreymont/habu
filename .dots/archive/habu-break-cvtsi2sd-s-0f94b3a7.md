---
title: "Break cvtsi2sd's false dependency in tier 0 x86-64"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-26T17:13:53.296822+01:00"
closed-at: "2026-12-26T17:17:57.687903+01:00"
---

Problem: src/arch/x86-64/t0-x64.f:796-797 emits cvtsi2sd into an xmm register without clearing it first, so the conversion waits on the register's previous writer (found by the f32 design, 2026-12-24). Acceptance: the emitted sequence breaks the dependency (xorps/pxor of the destination first), checked in the emitted bytes; x86-64 cross-build and its float tests pass. Depends: none. Claim: unassigned.
