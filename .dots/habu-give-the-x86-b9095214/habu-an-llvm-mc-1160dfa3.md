---
title: An llvm-mc-pinned arm64 encoder test
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:13.194956+01:00"
---

Problem: arm64's encoder test is tools/asm-src-test.f (62 lines, in tools/); x86-64's is test/compiler/x86-64-asm.f (841 lines) whose expectations come from llvm-mc. x86-64's shape is the target. Source: Joel 2026-12-23 "why is x86 different from arm? should it not be the same?"; census of master 13f6ac5d. Acceptance: test/compiler/arm64-asm.f checks arm64's encoders against llvm-mc-pinned bytes as x86-64-asm.f does, and replaces tools/asm-src-test.f. Depends: none. Claim: unassigned.
