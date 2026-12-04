---
title: Inline the zero-count primitives in T0
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T08:30:06.663145+01:00"
---

Problem: src/habu/t0.f calls the kernel bodies of leading-zeros and trailing-zeros instead of inlining them (EMIT-CLZ, EMIT-CTZ and their per-target cells sit unused): the inline rows' fold quotations ([: leading-zeros ;]) run in the hb that builds the tree, so they wait until the installed hb carries both primitives (docs/bootstrap.md 'Staged hosts'). Acceptance: OP-MAP 73 and 74 and their INLINE rows (UNARY with EMIT-CLZ/EMIT-CTZ) are back in t0.f; the installed hb builds the tree, rc 0; a compiled word using each emits the CLZ/CTZ form on arm64, x86-64 and Wasm. Depends: the next install. Claim: unassigned.
