---
title: A power-of-two literal multiplies
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T07:20:42.573088+01:00"
---

Problem: T0's MUL2 (src/habu/t0.f:510-560) emits a multiply for a literal that is a power of two (arm64: mov x16,#8; mul), where cells shifts; buffer element access and index bodies pay it. Acceptance: a multiply by a power-of-two literal lowers to a shift on every T0 target. Depends: none.
