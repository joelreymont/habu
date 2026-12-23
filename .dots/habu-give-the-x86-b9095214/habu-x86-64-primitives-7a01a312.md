---
title: "x86-64 primitives in arm64's subject packages"
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:13.133505+01:00"
---

Problem: arm64's builder is 21 subject packages (ENGINE-EMIT, DEFWRITE, CRASH, ...); x86-64's bodies and routines are one package X64KERNEL over kernel-x64.f, arch/x86-64/kernel.f and both seams' rows.f (kernel-x64.f:3452 calls its definition rows the twins of habu2.f DEFWRITE's). Source: Joel 2026-12-23 "why is x86 different from arm? should it not be the same?"; census of master 13f6ac5d. Acceptance: x86-64's builder is split into the same subject packages as arm64's, each a module by docs/forth.md "Packages", so a twin is found under the same name. Depends: habu-split-src-habu-6a45386d. Claim: unassigned.
