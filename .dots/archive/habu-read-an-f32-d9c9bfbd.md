---
title: Read an f32 natively
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T21:33:20.719576+01:00"
closed-at: "2026-12-26T22:42:47.567058+01:00"
close-reason: "F32:WIDEN and F32:NARROW are F32's own primitives, inlined by tier 0 on arm64, x86-64 and Wasm"
---

Problem: src/lib/float32.f WIDEN (:46-62) converts an f32 to f64 in integer code; it is 16% of a Maki assembly edit (tim, weltbau pocketfold-report.md:54). Acceptance: an f32 read costs what the hardware conversion costs on every target, NaN behaviour as float32.f promises, measured before and after. Names Joel approved 2026-12-26 (interview, his chosen options): A64ASM:ENC-FCVTSD, A64ASM:ENC-FCVTDS, A64ICODE:FCVTSD,, A64ICODE:FCVTDS,, X64ASM:ENC-CVTSS2SD-RR, X64ASM:ENC-CVTSD2SS-RR, WCODE:OP-F32-DEMOTE-F64, WCODE:OP-F64-PROMOTE-F32, WCODE:OP-I32-REINTERPRET-F32, WCODE:OP-F32-REINTERPRET-I32. Design: /tmp/jerry-bugs/design-f32widen-out.md. Depends: none. Claim: unassigned.
