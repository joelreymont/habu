---
title: One spelling of each arch in paths
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:13.286473+01:00"
---

Problem: the seam directories say aarch64 (src/os/linux-aarch64, macos-aarch64: 6 files, 41 refs) while the arch directory says arm64; x86-64 uses one spelling. x86-64's shape is the target. Source: Joel 2026-12-23 "why is x86 different from arm? should it not be the same?"; census of master 13f6ac5d. Acceptance: each arch has one spelling in every path; code names (HB-TARGET-ARCH$, profile ids) are out of scope. Depends: none. Claim: unassigned.
