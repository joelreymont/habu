---
title: One kernel entry in the build
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:13.301491+01:00"
---

Problem: tools/hb-build-core.f KERNEL-FILES loads a seam root (src/os/{linux,windows}-x86-64/kernel.f) and repeats the unsupported-OS check for x86-64 only, with a macos branch that can never run, where its arm64 branch only requires src/arch/arm64/kernel-engine.f or kernel-program.f. Source: Joel 2026-12-23 "why is x86 different from arm? should it not be the same?"; census of master 13f6ac5d. Acceptance: KERNEL-FILES requires src/arch/<arch>/kernel-engine.f or kernel-program.f for every arch, whose kernel-object.f requires its seam; the seam roots and the dead branch go. Depends: habu-pkg-the-x86-bec1ef64. Claim: unassigned.
