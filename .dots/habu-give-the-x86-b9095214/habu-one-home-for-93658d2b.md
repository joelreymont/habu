---
title: "One home for each arch's machine code"
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:13.116465+01:00"
---

Problem: the arch builders live in two places under two naming rules: arm64's habu1.f, habu2.f, crash.f, rt.f in src/habu with names that do not say the arch, x86-64's kernel-x64.f, boot-x64.f, crash-x64.f in src/habu with -x64 names and its boot.f, kernel.f, rt.f, fault.f, float.f in src/arch/x86-64. Source: Joel 2026-12-23 "why is x86 different from arm? should it not be the same?"; census of master 13f6ac5d. Acceptance: every arch's machine code is under src/arch/<arch>/ with the same base names on both arches (bodies, routines, rt, boot, crash, kernel-object, link); src/habu holds only arch-neutral code; src/habu/AGENTS.md and src/arch/AGENTS.md list no exceptions; every path reference and the one-package ledger follow. Depends: none. Claim: unassigned.
