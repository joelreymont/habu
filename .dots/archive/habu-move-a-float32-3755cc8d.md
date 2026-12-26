---
title: "Move a float32 buffer's values in one step each"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-26T17:13:53.283641+01:00"
closed-at: "2026-12-26T17:17:17.864428+01:00"
---

Problem: src/lib/float32-buffer.f:15-25 moves each f32 value's bytes one at a time (found by the f32 design, 2026-12-24). Acceptance: each value moves by one 32-bit load or store; float32 buffer tests unchanged and passing. Depends: none. Claim: unassigned.
