---
title: "arm64's OS code in seam files"
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:13.164168+01:00"
---

Problem: arm64 branches on the OS inline at emit time (habu1.f 58, habu2.f 10, crash.f 36 HB-TARGET-LINUX?/MACOS? IF sites; arm64/boot.f two [if] blocks), where x86-64 keeps OS code in its seam (src/os/linux-x86-64/boot.f, fault-frame.f, rows.f), as src/os/AGENTS.md says a builder selects a seam instead of branching. x86-64's shape is the target here. Source: Joel 2026-12-23 "why is x86 different from arm? should it not be the same?"; census of master 13f6ac5d. Acceptance: arm64's OS-specific emit code lives in src/os/{linux,macos}-arm64/ seam files; the shared arm64 builder has no OS branch; engines byte-identical. Depends: none. Claim: unassigned.
