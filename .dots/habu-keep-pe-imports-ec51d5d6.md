---
title: Keep PE imports where ELF and Mach-O keep theirs
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:48:38.331106+01:00"
---

Problem: the kernel object names the Mach-O and ELF import sections while PE's imports live in its writer (src/os/windows-x86-64/pe.f IMPORT$), so a new pair (arm64 Windows) cannot take the kernel object's shape. Joel 2026-12-02: separate architectures and target OSes (arm/macos, arm/windows, x86/windows). Acceptance: every writer takes its imports from the kernel object the same way; windows-x86-64 programs stay byte-identical. Depends: none. Claim: unassigned.
