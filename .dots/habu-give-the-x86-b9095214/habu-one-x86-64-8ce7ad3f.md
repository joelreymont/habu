---
title: One x86-64 start-up file
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:13.210290+01:00"
---

Problem: x86-64's start-up is split over src/habu/boot-x64.f (211 lines) and src/arch/x86-64/boot.f (166), where arm64 has one arch boot file (src/arch/arm64/boot.f). Source: Joel 2026-12-23 "why is x86 different from arm? should it not be the same?"; census of master 13f6ac5d. Acceptance: x86-64 has one arch boot file beside its seam's boot.f; engine byte-identical. Depends: none. Claim: unassigned.
