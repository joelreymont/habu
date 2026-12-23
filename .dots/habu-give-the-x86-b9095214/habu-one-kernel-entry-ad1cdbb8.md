---
title: One kernel entry in the build
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:13.301491+01:00"
---

Problem: tools/hb-build-core.f KERNEL-BODY (:922-929) loads a seam root (src/os/{linux,windows}-x86-64/kernel.f) and repeats the unsupported-OS check for x86-64 only, with a macos branch that can never run, where arm64's KERNEL-BODY only requires src/arch/arm64/kernel-object.f. Source: Joel 2026-12-23 "why is x86 different from arm? should it not be the same?"; census of master 13f6ac5d. Acceptance: KERNEL-BODY requires src/arch/<arch>/kernel-object.f for every arch, which requires its seam; the seam roots and the dead branch go. Depends: habu-pkg-the-x86-bec1ef64. Claim: unassigned.
